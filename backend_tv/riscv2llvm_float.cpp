/*
 * lifting for the scalar floating-point instructions: the F, D, Q, Zfh,
 * and Zfa extensions. riscv2llvm::lift() in riscv2llvm_insns.cpp
 * dispatches to these
 */

#include "backend_tv/riscv2llvm.h"

#include "llvm/ADT/APFloat.h"
#include "llvm/ADT/APInt.h"
#include "llvm/ADT/FloatingPointMode.h"

#define GET_INSTRINFO_ENUM
#include "Target/RISCV/RISCVGenInstrInfo.inc"

#define GET_REGINFO_ENUM
#include "Target/RISCV/RISCVGenRegisterInfo.inc"

using namespace std;
using namespace lifter;
using namespace llvm;

// Copied from MCTargetDesc/RISCVBaseInfo.h
enum RISCVFPRndMode {
  RNE = 0,
  RTZ = 1,
  RDN = 2,
  RUP = 3,
  RMM = 4,
  DYN = 7,
  Invalid
};

static bool isDefaultRoundingMode(int64_t mode) {
  // We assume that the dynamic rounding mode is RNE.
  return mode == RISCVFPRndMode::RNE || mode == RISCVFPRndMode::DYN;
}

Value *riscv2llvm::liftRoundedFP(Intrinsic::ID id, Type *ty,
                                 ArrayRef<Value *> operands, int64_t mode) {
  // Keep ordinary LLVM operations for the default environment, so existing
  // optimizations still apply. Explicit non-default modes need constrained FP.
  if (isDefaultRoundingMode(mode)) {
    switch (id) {
    case Intrinsic::experimental_constrained_sitofp:
      return createSIToFP(operands[0], ty);
    case Intrinsic::experimental_constrained_uitofp:
      return createUIToFP(operands[0], ty);
    case Intrinsic::experimental_constrained_fptrunc:
      return createFPTrunc(operands[0], ty);
    case Intrinsic::experimental_constrained_sqrt:
      return createSQRT(operands[0]);
    case Intrinsic::experimental_constrained_fadd:
      return createFAdd(operands[0], operands[1]);
    case Intrinsic::experimental_constrained_fsub:
      return createFSub(operands[0], operands[1]);
    case Intrinsic::experimental_constrained_fmul:
      return createFMul(operands[0], operands[1]);
    case Intrinsic::experimental_constrained_fdiv:
      return createFDiv(operands[0], operands[1]);
    case Intrinsic::experimental_constrained_fma:
      return createFusedMultiplyAdd(operands[0], operands[1], operands[2]);
    default:
      llvm_unreachable("Unhandled rounded FP operation");
    }
  }

  StringRef rounding;
  switch (mode) {
  case RISCVFPRndMode::RTZ:
    rounding = "round.towardzero";
    break;
  case RISCVFPRndMode::RDN:
    rounding = "round.downward";
    break;
  case RISCVFPRndMode::RUP:
    rounding = "round.upward";
    break;
  case RISCVFPRndMode::RMM:
    rounding = "round.tonearestaway";
    break;
  default:
    llvm_unreachable("Invalid RISC-V rounding mode");
  }

  SmallVector<Type *, 2> types{ty};
  if (id == Intrinsic::experimental_constrained_sitofp ||
      id == Intrinsic::experimental_constrained_uitofp ||
      id == Intrinsic::experimental_constrained_fptrunc)
    types.push_back(operands[0]->getType());
  auto decl = Intrinsic::getOrInsertDeclaration(LiftedModule, id, types);
  SmallVector<Value *, 5> args(operands.begin(), operands.end());
  args.push_back(MetadataAsValue::get(Ctx, MDString::get(Ctx, rounding)));
  // Floating-point exception flags are not modeled.
  args.push_back(
      MetadataAsValue::get(Ctx, MDString::get(Ctx, "fpexcept.ignore")));
  return CallInst::Create(decl, args, nextName(), LLVMBB);
}

static APFloat getFLIValue(unsigned imm, const fltSemantics &semantics) {
  assert(imm < 32 && "FLI immediate must be five bits");

  // RISC-V Unprivileged ISA, Zfa "Load-Immediate Instructions":
  // https://docs.riscv.org/reference/isa/unpriv/zfa.html#_load_immediate_instructions
  // These are the binary32 encodings from the FLI table. Entries 1, 30, and
  // 31 depend on the destination format and are handled separately.
  static constexpr uint32_t encodings[] = {
      0xbf800000, 0,          0x37800000, 0x38000000, 0x3b800000, 0x3c000000,
      0x3d800000, 0x3e000000, 0x3e800000, 0x3ea00000, 0x3ec00000, 0x3ee00000,
      0x3f000000, 0x3f200000, 0x3f400000, 0x3f600000, 0x3f800000, 0x3fa00000,
      0x3fc00000, 0x3fe00000, 0x40000000, 0x40200000, 0x40400000, 0x40800000,
      0x41000000, 0x41800000, 0x43000000, 0x43800000, 0x47000000, 0x47800000,
      0,          0,
  };

  if (imm == 1)
    return APFloat::getSmallestNormalized(semantics);
  if (imm == 30)
    return APFloat::getInf(semantics);
  if (imm == 31)
    return APFloat::getQNaN(semantics);

  APFloat value(APFloat::IEEEsingle(), APInt(32, encodings[imm]));
  if (&semantics != &APFloat::IEEEsingle()) {
    bool losesInfo;
    value.convert(semantics, APFloat::rmNearestTiesToEven, &losesInfo);
  }
  return value;
}

/// See also the helper function matchRoundingOp in
/// llvm/lib/Target/RISCV/RISCVISelLowering.cpp.
llvm::Value *riscv2llvm::liftRoundingToInt(llvm::Value *src, int64_t mode) {
  Intrinsic::ID IID;
  switch (mode) {
  case RISCVFPRndMode::DYN:
    IID = Intrinsic::rint;
    break;
  case RISCVFPRndMode::RMM:
    IID = Intrinsic::round;
    break;
  case RISCVFPRndMode::RNE:
    IID = Intrinsic::roundeven;
    break;
  case RISCVFPRndMode::RDN:
    IID = Intrinsic::floor;
    break;
  case RISCVFPRndMode::RUP:
    IID = Intrinsic::ceil;
    break;
  case RISCVFPRndMode::RTZ:
    IID = Intrinsic::trunc;
    break;
  default:
    llvm_unreachable("todo");
    break;
  }

  Function *decl =
      Intrinsic::getOrInsertDeclaration(LiftedModule, IID, src->getType());
  return CallInst::Create(decl, src, nextName(), LLVMBB);
}

void riscv2llvm::liftFLI() {
  auto operandTy = getFPType(getRegSize(CurInst->getOperand(0).getReg()));
  auto imm = CurInst->getOperand(1).getImm();
  updateOutputReg(
      ConstantFP::get(Ctx, getFLIValue(imm, operandTy->getFltSemantics())));
}

/*
 * conversions and moves
 */

// fcvt.{h,s,d,q}.{w,wu,l,lu}
void riscv2llvm::liftFCvtFromInt(unsigned srcBits, bool isSigned) {
  auto operandTy = getFPType(getRegSize(CurInst->getOperand(0).getReg()));
  Value *a = readFromRegOperand(1);
  if (srcBits != 64)
    a = createTrunc(a, getIntTy(srcBits));
  auto id = isSigned ? Intrinsic::experimental_constrained_sitofp
                     : Intrinsic::experimental_constrained_uitofp;
  updateOutputReg(
      liftRoundedFP(id, operandTy, {a}, CurInst->getOperand(2).getImm()));
}

// fcvt.{w,wu,l,lu}.{h,s,d,q}
void riscv2llvm::liftFCvtToInt(unsigned dstBits, bool isSigned) {
  auto ty = getIntTy(dstBits);
  auto f = readFromFPRegOperand(1);
  auto f_round = liftRoundingToInt(f, CurInst->getOperand(2).getImm());
  Value *a =
      isSigned ? createFPToSI_sat(f_round, ty) : createFPToUI_sat(f_round, ty);
  // RISC-V maps NaNs to the maximum integer, whereas LLVM maps them to 0.
  auto nanResult =
      isSigned ? getSignedMaxConst(dstBits) : getAllOnesConst(dstBits);
  a = createSelect(createIsFPClass(f, fcNan), nanResult, a);
  // a 32-bit result is sign-extended, even for the unsigned conversions
  updateOutputReg(a, /*SExt=*/dstBits == 32);
}

void riscv2llvm::liftFCvtModWD() {
  assert(CurInst->getOperand(2).getImm() == RISCVFPRndMode::RTZ);
  auto i32ty = getIntTy(32);
  auto i64ty = getIntTy(64);
  auto src = readFromFPRegOperand(1);
  auto bits = createBitCast(src, i64ty);
  auto exponent = createAnd(createRawLShr(bits, getUnsignedIntConst(52, 64)),
                            getUnsignedIntConst(0x7ff, 64));
  auto significand =
      createOr(createAnd(bits, getUnsignedIntConst((1ULL << 52) - 1, 64)),
               getUnsignedIntConst(1ULL << 52, 64));

  // A normal double has magnitude significand * 2^(exponent - 1023 - 52).
  // Extract the low integer word directly; a saturating FP conversion would
  // lose these bits for large finite inputs. Mask the shifts so both arms of
  // the select are defined even for exponents outside the useful range.
  auto shiftBias = getUnsignedIntConst(1023 + 52, 64);
  auto right = createMaskedLShr(significand, createSub(shiftBias, exponent));
  auto left = createMaskedShl(significand, createSub(exponent, shiftBias));
  auto shiftRight = createICmp(ICmpInst::ICMP_ULT, exponent, shiftBias);
  auto magnitude = createTrunc(createSelect(shiftRight, right, left), i32ty);
  auto negative =
      createICmp(ICmpInst::ICMP_SLT, bits, getUnsignedIntConst(0, 64));
  auto zero = getUnsignedIntConst(0, 32);
  auto result = createSelect(negative, createSub(zero, magnitude), magnitude);

  // Values below 1 truncate to zero. At unbiased exponents >= 52+32, every
  // finite value is a multiple of 2^32. The upper range also includes
  // infinities and NaNs, for which FCVTMOD explicitly returns zero.
  auto atLeastOne =
      createICmp(ICmpInst::ICMP_UGE, exponent, getUnsignedIntConst(1023, 64));
  auto hasLowBits = createICmp(ICmpInst::ICMP_ULT, exponent,
                               getUnsignedIntConst(1023 + 52 + 32, 64));
  result = createSelect(createAnd(atLeastOne, hasLowBits), result, zero);
  updateOutputReg(result, /*SExt=*/true);
}

// conversions between FP formats. a 16-bit register holds a half, except
// that Zfbfmin's fcvt.bf16.s and fcvt.s.bf16 give the format explicitly. as
// for the other conversions, a NaN result is the canonical NaN (0x7fc0 for
// BF16), and fcvt.s.bf16 is exact, so its rm field doesn't matter
void riscv2llvm::liftFCvtFP(FPFormat srcFmt, FPFormat tgtFmt) {
  auto srcSize = getRegSize(CurInst->getOperand(1).getReg());
  auto tgtSize = getRegSize(CurInst->getOperand(0).getReg());
  auto tgtTy = getFPType(tgtSize, tgtFmt);
  auto src = readFromFPRegOperand(1, getFPType(srcSize, srcFmt));
  auto tgt = srcSize > tgtSize
                 ? liftRoundedFP(Intrinsic::experimental_constrained_fptrunc,
                                 tgtTy, {src}, CurInst->getOperand(2).getImm())
                 : createFPExt(src, tgtTy);
  updateOutputReg(canonicalizeNaN(tgt));
}

// fmv.{h,w,d}.x
void riscv2llvm::liftFMvToFP() {
  auto operandSize = getRegSize(CurInst->getOperand(0).getReg());
  auto operandTy = getFPType(operandSize);
  auto a = readFromRegOperand(1);
  if (operandSize != 64)
    a = createTrunc(a, getIntTy(operandSize));
  auto f = createBitCast(a, operandTy);
  updateOutputReg(f);
}

// fmv.x.{h,w,d}
void riscv2llvm::liftFMvFromFP() {
  auto a = readFromFPRegOperand(1, /*checkNaNBox=*/false);
  auto f = createBitCast(
      a, IntegerType::getIntNTy(a->getContext(),
                                a->getType()->getScalarSizeInBits()));
  // Upper bits are filled with the fp number's sign bit.
  updateOutputReg(f, true);
}

/*
 * arithmetic
 */

// Zfa round-to-integer. Rounds rs1 to an integral value using the
// rounding mode in the rm field, returning the result in the same FP
// format. Zeroes and infinities are returned unmodified, which is also
// what the LLVM rounding intrinsics do. FROUNDNX additionally raises the
// inexact flag; since we don't model fflags, it lifts identically.
void riscv2llvm::liftFRound() {
  auto a = readFromFPRegOperand(1);
  auto res = liftRoundingToInt(a, CurInst->getOperand(2).getImm());
  updateOutputReg(canonicalizeNaN(res));
}

void riscv2llvm::liftFSqrt() {
  auto a = readFromFPRegOperand(1);
  auto res = liftRoundedFP(Intrinsic::experimental_constrained_sqrt,
                           a->getType(), {a}, CurInst->getOperand(2).getImm());
  updateOutputReg(canonicalizeNaN(res));
}

// fadd, fsub, fmul, fdiv; id is the constrained intrinsic
void riscv2llvm::liftFPBinary(Intrinsic::ID id) {
  auto operandTy = getFPType(getRegSize(CurInst->getOperand(0).getReg()));
  auto a = readFromFPRegOperand(1);
  auto b = readFromFPRegOperand(2);
  auto res =
      liftRoundedFP(id, operandTy, {a, b}, CurInst->getOperand(3).getImm());
  updateOutputReg(canonicalizeNaN(res));
}

// fmin and fmax use minimumNumber/maximumNumber (minimumnum and
// maximumnum); Zfa's fminm and fmaxm use IEEE minimum/maximum, where
// either NaN input produces a canonical NaN
void riscv2llvm::liftFMinMax(Intrinsic::ID id) {
  auto operandTy = getFPType(getRegSize(CurInst->getOperand(0).getReg()));
  auto a = readFromFPRegOperand(1);
  auto b = readFromFPRegOperand(2);
  auto decl = Intrinsic::getOrInsertDeclaration(LiftedModule, id, operandTy);
  auto res = CallInst::Create(decl, {a, b}, nextName(), LLVMBB);
  updateOutputReg(canonicalizeNaN(res));
}

// fsgnj and fsgnjn
void riscv2llvm::liftFSgnj(bool negate) {
  auto a = readFromFPRegOperand(1);
  auto b = readFromFPRegOperand(2);
  auto res = createCopySign(a, negate ? createFNeg(b) : b);
  updateOutputReg(res);
}

void riscv2llvm::liftFSgnjx() {
  auto operandSize = getRegSize(CurInst->getOperand(0).getReg());
  auto operandTy = getFPType(operandSize);
  auto a = readFromFPRegOperand(1);
  auto b = readFromFPRegOperand(2);
  auto bitsTy = getIntTy(operandSize);
  auto abits = createBitCast(a, bitsTy);
  auto bbits = createBitCast(b, bitsTy);
  auto amt = getUnsignedIntConst(operandSize - 1, operandSize);
  auto asign = createTrunc(createRawLShr(abits, amt), getIntTy(1));
  auto bsign = createTrunc(createRawLShr(bbits, amt), getIntTy(1));
  auto ressign = createXor(asign, bsign);
  auto resbit = createRawShl(createZExt(ressign, bitsTy), amt);
  auto one = getUnsignedIntConst(1, operandSize);
  auto nosign = createRawLShr(createRawShl(abits, one), one);
  auto res = createOr(nosign, resbit);
  updateOutputReg(createBitCast(res, operandTy));
}

void riscv2llvm::liftFCompare(FCmpInst::Predicate pred) {
  auto a = readFromFPRegOperand(1);
  auto b = readFromFPRegOperand(2);
  auto res = createFCmp(pred, a, b);
  updateOutputReg(createZExt(res, getIntTy(64)));
}

// fmadd: a*b+c, fmsub: a*b-c, fnmsub: -(a*b)+c, fnmadd: -(a*b)-c
void riscv2llvm::liftFMulAdd(bool negProduct, bool negAddend) {
  auto operandTy = getFPType(getRegSize(CurInst->getOperand(0).getReg()));
  Value *a = readFromFPRegOperand(1);
  auto b = readFromFPRegOperand(2);
  Value *c = readFromFPRegOperand(3);
  // Negate operands before the fused operation: negating the rounded sum
  // gives the wrong sign for exact zero and reverses directed rounding.
  if (negProduct)
    a = createFNeg(a);
  if (negAddend)
    c = createFNeg(c);
  auto res = liftRoundedFP(Intrinsic::experimental_constrained_fma, operandTy,
                           {a, b, c}, CurInst->getOperand(4).getImm());
  updateOutputReg(canonicalizeNaN(res));
}

void riscv2llvm::liftFClass() {
  auto i64ty = getIntTy(64);
  auto a = readFromFPRegOperand(1);
  Value *res = ConstantInt::get(i64ty, 1); // fcNegInf -> 1 << 0
  auto createIte = [&](FPClassTest test, uint32_t Bit) {
    res = createSelect(createIsFPClass(a, test),
                       ConstantInt::get(i64ty, 1ULL << Bit), res);
  };
  createIte(fcNegNormal, 1);
  createIte(fcNegSubnormal, 2);
  createIte(fcNegZero, 3);
  createIte(fcPosZero, 4);
  createIte(fcPosSubnormal, 5);
  createIte(fcPosNormal, 6);
  createIte(fcPosInf, 7);
  createIte(fcSNan, 8);
  createIte(fcQNan, 9);
  updateOutputReg(res);
}

/*
 * loads and stores
 */

void riscv2llvm::liftFLoad() {
  auto operandTy = getFPType(getRegSize(CurInst->getOperand(0).getReg()));
  Value *ptr = getPointerOperand();
  Value *loaded = createLoad(operandTy, ptr);
  updateOutputReg(loaded);
}

void riscv2llvm::liftFStore() {
  auto value = readFromFPRegOperand(0, /*checkNaNBox=*/false);
  auto ptr = getPointerOperand();
  createStore(value, ptr);
}
