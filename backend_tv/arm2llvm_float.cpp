#include "backend_tv/arm2llvm.h"

#include "Target/AArch64/MCTargetDesc/AArch64MCAsmInfo.h"

#include "llvm/ADT/FloatingPointMode.h"

#include <cmath>

using namespace lifter;
using namespace llvm;

void arm2llvm::lift_fccmp() {
  auto a = readFromFPOperand(0);
  auto b = readFromFPOperand(1);

  auto [imm_n, imm_z, imm_c, imm_v] = splitImmNZCV(getImm(2));
  auto [n, z, c, v] = FPCompare(a, b);

  auto cond = conditionHolds(getImm(3));

  auto new_n = createSelect(cond, n, imm_n);
  auto new_z = createSelect(cond, z, imm_z);
  auto new_c = createSelect(cond, c, imm_c);
  auto new_v = createSelect(cond, v, imm_v);

  setN(new_n);
  setZ(new_z);
  setC(new_c);
  setV(new_v);
}

void arm2llvm::lift_fcmp(unsigned opcode) {
  auto operandSize = getRegSize(CurInst->getOperand(0).getReg());
  auto a = readFromFPOperand(0);
  Value *b;
  if (opcode == AArch64::FCMPHri || opcode == AArch64::FCMPSri ||
      opcode == AArch64::FCMPDri || opcode == AArch64::FCMPEHri ||
      opcode == AArch64::FCMPESri || opcode == AArch64::FCMPEDri) {
    b = ConstantFP::get(getFPType(operandSize), 0.0);
  } else {
    b = readFromFPOperand(1);
  }
  auto [n, z, c, v] = FPCompare(a, b);
  setN(n);
  setZ(z);
  setC(c);
  setV(v);
}

// FPSqrt: a NaN operand goes through FPProcessNaN, and the square root of
// a negative number other than -0.0 is the default NaN
void arm2llvm::lift_fsqrt() { updateOutputReg(armSqrt(readFromFPOperand(1))); }

// FPSqrt, lane-wise on a vector
Value *arm2llvm::armSqrt(Value *a) {
  Value *res = createSQRT(a);
  res = createSelect(createIsFPClass(res, fcNan), armDefaultNaN(a->getType()),
                     res);
  return createSelect(createIsFPClass(a, fcNan), armQuietNaN(a), res);
}

void arm2llvm::lift_fnm(unsigned opcode) {
  auto &op0 = CurInst->getOperand(0);
  auto &op1 = CurInst->getOperand(1);
  auto &op2 = CurInst->getOperand(2);
  auto &op3 = CurInst->getOperand(3);
  assert(op0.isReg() && op1.isReg() && op2.isReg() && op3.isReg());

  bool negateProduct = false, negateAddend = false;
  switch (opcode) {
  case AArch64::FMSUBHrrr:
  case AArch64::FMSUBSrrr:
  case AArch64::FMSUBDrrr: {
    negateProduct = true;
    break;
  }
  case AArch64::FNMADDHrrr:
  case AArch64::FNMADDSrrr:
  case AArch64::FNMADDDrrr: {
    negateAddend = true;
    negateProduct = true;
    break;
  }
  case AArch64::FNMSUBHrrr:
  case AArch64::FNMSUBSrrr:
  case AArch64::FNMSUBDrrr: {
    negateAddend = true;
    break;
  }
  }

  auto a = readFromFPOperand(1);
  auto b = readFromFPOperand(2);
  auto c = readFromFPOperand(3);

  // FPNeg flips the sign bit of a NaN too, before FPMulAdd sees it
  if (negateProduct) {
    a = createFNeg(a);
  }
  if (negateAddend) {
    c = createFNeg(c);
  }

  updateOutputReg(armMulAdd(c, a, b));
}

// FPMulAdd(addend, op1, op2): the NaN cases, as in the Arm pseudocode with
// FPCR.AH and FPCR.DN clear. otherwise LLVM's fma is exact, including the
// sign of a zero result in round to nearest. works lane-wise on vectors
Value *arm2llvm::armMulAdd(Value *addend, Value *op1, Value *op2) {
  auto *ty = addend->getType();
  Value *res = createFusedMultiplyAdd(op1, op2, addend);
  // with no NaN operand, a NaN result is an invalid operation (inf * 0, or
  // inf - inf), which gives the default NaN
  res = createSelect(createIsFPClass(res, fcNan), armDefaultNaN(ty), res);

  // FPProcessNaNs3(addend, op1, op2): the first sNaN, else the first qNaN,
  // quieted
  auto *aS = createIsFPClass(addend, fcSNan);
  auto *s1 = createIsFPClass(op1, fcSNan);
  auto *s2 = createIsFPClass(op2, fcSNan);
  auto *aN = createIsFPClass(addend, fcNan);
  auto *n1 = createIsFPClass(op1, fcNan);
  Value *nan = createSelect(
      aS, addend,
      createSelect(
          s1, op1,
          createSelect(s2, op2,
                       createSelect(aN, addend, createSelect(n1, op1, op2)))));
  nan = armQuietNaN(nan);
  // a qNaN addend with inf * 0 gives the default NaN instead
  auto *inf1 = createIsFPClass(op1, fcInf);
  auto *inf2 = createIsFPClass(op2, fcInf);
  auto *zero1 = createIsFPClass(op1, fcZero);
  auto *zero2 = createIsFPClass(op2, fcZero);
  auto *infTimesZero =
      createOr(createAnd(inf1, zero2), createAnd(zero1, inf2));
  nan = createSelect(
      createAnd(createIsFPClass(addend, fcQNan), infTimesZero),
      armDefaultNaN(ty), nan);

  auto *anyNaN =
      createOr(aN, createOr(n1, createIsFPClass(op2, fcNan)));
  return createSelect(anyNaN, nan, res);
}

void arm2llvm::lift_fmla_mls(unsigned opcode) {
  auto &op1 = CurInst->getOperand(1);
  auto &op2 = CurInst->getOperand(2);
  auto &op3 = CurInst->getOperand(3);
  auto &op4 = CurInst->getOperand(4);
  assert(op1.isReg() && op2.isReg() && op3.isReg() && op4.isImm());

  bool negateProduct = false;
  switch (opcode) {
  case AArch64::FMLSv1i16_indexed:
  case AArch64::FMLSv1i32_indexed:
  case AArch64::FMLSv1i64_indexed: {
    negateProduct = true;
    break;
  }
  }

  auto eltSize = getRegSize(op2.getReg());
  auto c = readFromFPOperand(1);
  auto a = readFromFPOperand(2);
  auto b = getIndexedFPElement(op4.getImm(), eltSize, op3.getReg());

  // FPMulAdd(c, a, b), with FPNeg applied to a first for FMLS
  if (negateProduct)
    a = createFNeg(a);
  updateOutputReg(armMulAdd(c, a, b));
}

void arm2llvm::lift_fmul_idx(unsigned opcode) {
  auto &op0 = CurInst->getOperand(0);
  auto &op1 = CurInst->getOperand(1);
  auto &op2 = CurInst->getOperand(2);
  auto &op3 = CurInst->getOperand(3);
  assert(op0.isReg() && op1.isReg() && op2.isReg() && op3.isImm());
  Instruction::BinaryOps op;
  switch (opcode) {
  case AArch64::FMULv1i16_indexed:
  case AArch64::FMULv1i32_indexed:
  case AArch64::FMULv1i64_indexed: {
    op = Instruction::FMul;
    break;
  }
  default: {
    assert(false && "missed a case");
  }
  }

  auto eltSize = getRegSize(op1.getReg());
  auto a = readFromFPOperand(1);
  auto b = getIndexedFPElement(op3.getImm(), eltSize, op2.getReg());
  updateOutputReg(armBinopNaNs(a, b, createBinop(a, b, op)));
}

void arm2llvm::lift_fpbinop(unsigned opcode) {
  Instruction::BinaryOps op;
  if (opcode == AArch64::FADDHrr || opcode == AArch64::FADDSrr ||
      opcode == AArch64::FADDDrr) {
    op = Instruction::FAdd;
  } else if (opcode == AArch64::FMULHrr || opcode == AArch64::FMULSrr ||
             opcode == AArch64::FMULDrr || opcode == AArch64::FNMULHrr ||
             opcode == AArch64::FNMULSrr || opcode == AArch64::FNMULDrr) {
    op = Instruction::FMul;
  } else if (opcode == AArch64::FDIVHrr || opcode == AArch64::FDIVSrr ||
             opcode == AArch64::FDIVDrr) {
    op = Instruction::FDiv;
  } else if (opcode == AArch64::FSUBHrr || opcode == AArch64::FSUBSrr ||
             opcode == AArch64::FSUBDrr || opcode == AArch64::FABD16 ||
             opcode == AArch64::FABD32 || opcode == AArch64::FABD64) {
    op = Instruction::FSub;
  } else {
    assert(false && "missed a case");
  }

  auto a = readFromFPOperand(1);
  auto b = readFromFPOperand(2);

  // FPAdd, FPSub, FPMul, FPDiv; FNMUL negates FPMul's result, NaN or not, and
  // FABD likewise clears the sign of FPSub's
  Value *res = armBinopNaNs(a, b, createBinop(a, b, op));
  if (opcode == AArch64::FNMULHrr || opcode == AArch64::FNMULSrr ||
      opcode == AArch64::FNMULDrr) {
    res = createFNeg(res);
  } else if (opcode == AArch64::FABD16 || opcode == AArch64::FABD32 ||
             opcode == AArch64::FABD64) {
    res = createFAbs(res);
  }
  updateOutputReg(res);
}

// The NaN rules of the Arm pseudocode (shared/functions/float in the ISA
// XML), assuming FPCR.AH, FPCR.DN, and FPCR.AHP are clear, as they are by
// default. The NaN an instruction returns is fully determined, unlike the
// NaN an LLVM FP operation returns, so lifting to LLVM operations alone makes
// the lifted code less defined than the hardware, causing false alarms.
// These work on scalars and, lane-wise, on vectors.

// FPProcessNaN: an sNaN gets its quiet bit set, and a qNaN is unchanged
Value *arm2llvm::armQuietNaN(Value *nan) {
  auto *ty = nan->getType();
  unsigned eltBits = ty->getScalarSizeInBits();
  auto *intTy = ty->getWithNewType(Type::getIntNTy(Ctx, eltBits));
  unsigned quietBit =
      APFloat::semanticsPrecision(ty->getScalarType()->getFltSemantics()) - 2;
  auto *quietMask =
      ConstantInt::get(intTy, APInt::getOneBitSet(eltBits, quietBit));
  return createBitCast(createOr(createBitCast(nan, intTy), quietMask), ty);
}

// FPProcessNaNs: the first sNaN operand if there is one, otherwise the first
// qNaN operand, quieted. meaningful only when a or b is a NaN
Value *arm2llvm::armProcessNaNs(Value *a, Value *b) {
  auto *aSNaN = createIsFPClass(a, fcSNan);
  auto *bSNaN = createIsFPClass(b, fcSNan);
  auto *aNaN = createIsFPClass(a, fcNan);
  auto *nan =
      createSelect(aSNaN, a, createSelect(bSNaN, b, createSelect(aNaN, a, b)));
  return armQuietNaN(nan);
}

// FPDefaultNaN: positive, quiet, and with an otherwise zero payload
Value *arm2llvm::armDefaultNaN(Type *ty) {
  auto &sem = ty->getScalarType()->getFltSemantics();
  return ConstantFP::get(ty, APFloat::getQNaN(sem));
}

// a two-operand operation such as FPAdd: a NaN operand goes through
// FPProcessNaNs, and an invalid operation on numbers (inf - inf, 0 * inf,
// 0 / 0, inf / inf) gives the default NaN. res is the LLVM operation's
// result, which is exact whenever it is not a NaN
Value *arm2llvm::armBinopNaNs(Value *a, Value *b, Value *res) {
  res = createSelect(createIsFPClass(res, fcNan), armDefaultNaN(res->getType()),
                     res);
  return createSelect(createFCmp(FCmpInst::FCMP_UNO, a, b),
                      armProcessNaNs(a, b), res);
}

// FPConvertNaN: the sign is kept, the result is quiet, and the payload below
// the quiet bit is truncated or zero-extended at its most significant end
Value *arm2llvm::armConvertNaN(Value *op, Type *dstTy) {
  auto *srcTy = op->getType();
  unsigned srcBits = srcTy->getScalarSizeInBits();
  unsigned dstBits = dstTy->getScalarSizeInBits();
  // the payload bits below the quiet bit
  unsigned srcPay =
      APFloat::semanticsPrecision(srcTy->getScalarType()->getFltSemantics()) -
      2;
  unsigned dstPay =
      APFloat::semanticsPrecision(dstTy->getScalarType()->getFltSemantics()) -
      2;
  auto *srcIntTy = srcTy->getWithNewType(Type::getIntNTy(Ctx, srcBits));
  auto *dstIntTy = dstTy->getWithNewType(Type::getIntNTy(Ctx, dstBits));
  auto *bits = createBitCast(op, srcIntTy);

  Value *pay = createAnd(
      bits, ConstantInt::get(srcIntTy, APInt::getLowBitsSet(srcBits, srcPay)));
  if (srcPay > dstPay)
    pay = createRawLShr(pay, ConstantInt::get(srcIntTy, srcPay - dstPay));
  pay = srcBits > dstBits   ? createTrunc(pay, dstIntTy)
        : srcBits < dstBits ? createZExt(pay, dstIntTy)
                            : pay;
  if (dstPay > srcPay)
    pay = createRawShl(pay, ConstantInt::get(dstIntTy, dstPay - srcPay));

  // the sign, then all-ones exponent and quiet bit
  Value *sign = createRawLShr(bits, ConstantInt::get(srcIntTy, srcBits - 1));
  sign = srcBits > dstBits   ? createTrunc(sign, dstIntTy)
         : srcBits < dstBits ? createZExt(sign, dstIntTy)
                             : sign;
  sign = createRawShl(sign, ConstantInt::get(dstIntTy, dstBits - 1));
  auto *ones = ConstantInt::get(
      dstIntTy, APInt::getBitsSet(dstBits, dstPay, dstBits - 1));
  return createBitCast(createOr(createOr(sign, ones), pay), dstTy);
}

// The exact semantics of the Arm pseudocode functions FPMin, FPMax, FPMinNum
// and FPMaxNum (shared/functions/float/fpmin etc. in the ISA XML), assuming
// FPCR.AH, FPCR.DN, and FPCR.FZ are all clear. a and b are scalars or vectors
// of half, float or double; vectors are handled lane-wise.
//
// We don't lift to llvm.minnum and friends: those leave the NaN result and the
// treatment of sNaN operands non-deterministic, which makes the lifted code
// less defined than the hardware. In particular, LLVM lowers llvm.minimumnum
// by first quieting each operand with FMINNM x, x, x; lifted as llvm.minnum,
// that is allowed to return its sNaN operand unchanged, causing false alarms.
Value *arm2llvm::createArmFPMinMax(Value *a, Value *b, bool isMin, bool isNum) {
  auto *ty = a->getType();

  if (isNum) {
    // FPMinNum/FPMaxNum: if exactly one operand is a qNaN, replace it with the
    // infinity that loses the comparison. sNaN operands are left alone, so
    // they make the result NaN below.
    auto *aQNaN = createIsFPClass(a, fcQNan);
    auto *bQNaN = createIsFPClass(b, fcQNan);
    auto *inf = ConstantFP::getInfinity(ty, /*Negative=*/!isMin);
    auto *newA = createSelect(createAnd(aQNaN, createNot(bQNaN)), inf, a);
    auto *newB = createSelect(createAnd(bQNaN, createNot(aQNaN)), inf, b);
    a = newA;
    b = newB;
  }

  // FPProcessNaNs/FPProcessNaN: the result is the first sNaN operand if there
  // is one, otherwise the first qNaN operand, and it is quieted
  auto *quieted = armProcessNaNs(a, b);

  // otherwise, an ordinary comparison where -0.0 < +0.0; with no NaN operands,
  // llvm.minimum and llvm.maximum are exactly that
  auto *decl = Intrinsic::getOrInsertDeclaration(
      LiftedModule, isMin ? Intrinsic::minimum : Intrinsic::maximum, ty);
  Value *num = CallInst::Create(decl, {a, b}, nextName(), LLVMBB);

  auto *anyNaN = createFCmp(FCmpInst::FCMP_UNO, a, b);
  return createSelect(anyNaN, quieted, num);
}

namespace {

// FMIN, FMAX, FMINNM, FMAXNM. isNum selects the NM forms (FPMinNum,
// FPMaxNum). the scalar forms (Hrr, Srr, Drr) read FP registers
struct FMinMaxInfo {
  unsigned opcode;
  bool isMin;
  bool isNum;
  bool scalar;
  unsigned eltSize;
  unsigned numElts;
};

const FMinMaxInfo fminmaxInfos[] = {
    {AArch64::FMINHrr, true, false, true, 16, 1},
    {AArch64::FMINSrr, true, false, true, 32, 1},
    {AArch64::FMINDrr, true, false, true, 64, 1},
    {AArch64::FMINv4f16, true, false, false, 16, 4},
    {AArch64::FMINv8f16, true, false, false, 16, 8},
    {AArch64::FMINv2f32, true, false, false, 32, 2},
    {AArch64::FMINv4f32, true, false, false, 32, 4},
    {AArch64::FMINv2f64, true, false, false, 64, 2},
    {AArch64::FMAXHrr, false, false, true, 16, 1},
    {AArch64::FMAXSrr, false, false, true, 32, 1},
    {AArch64::FMAXDrr, false, false, true, 64, 1},
    {AArch64::FMAXv4f16, false, false, false, 16, 4},
    {AArch64::FMAXv8f16, false, false, false, 16, 8},
    {AArch64::FMAXv2f32, false, false, false, 32, 2},
    {AArch64::FMAXv4f32, false, false, false, 32, 4},
    {AArch64::FMAXv2f64, false, false, false, 64, 2},
    {AArch64::FMINNMHrr, true, true, true, 16, 1},
    {AArch64::FMINNMSrr, true, true, true, 32, 1},
    {AArch64::FMINNMDrr, true, true, true, 64, 1},
    {AArch64::FMINNMv4f16, true, true, false, 16, 4},
    {AArch64::FMINNMv8f16, true, true, false, 16, 8},
    {AArch64::FMINNMv2f32, true, true, false, 32, 2},
    {AArch64::FMINNMv4f32, true, true, false, 32, 4},
    {AArch64::FMINNMv2f64, true, true, false, 64, 2},
    {AArch64::FMAXNMHrr, false, true, true, 16, 1},
    {AArch64::FMAXNMSrr, false, true, true, 32, 1},
    {AArch64::FMAXNMDrr, false, true, true, 64, 1},
    {AArch64::FMAXNMv4f16, false, true, false, 16, 4},
    {AArch64::FMAXNMv8f16, false, true, false, 16, 8},
    {AArch64::FMAXNMv2f32, false, true, false, 32, 2},
    {AArch64::FMAXNMv4f32, false, true, false, 32, 4},
    {AArch64::FMAXNMv2f64, false, true, false, 64, 2},
};

enum class PairwiseKind {
  Vector,     // FMINP etc: lane e combines lanes 2e and 2e+1 of Vm:Vn
  ScalarPair, // FMINP etc, scalar: combines the source's two lanes
  Across,     // FMINV etc: reduces all the source's lanes
};

// numElts is the lane count of each source
struct FMinMaxPairwiseInfo {
  unsigned opcode;
  bool isMin;
  bool isNum;
  PairwiseKind kind;
  unsigned eltSize;
  unsigned numElts;
};

const FMinMaxPairwiseInfo fminmaxPairwiseInfos[] = {
    {AArch64::FMINPv4f16, true, false, PairwiseKind::Vector, 16, 4},
    {AArch64::FMINPv8f16, true, false, PairwiseKind::Vector, 16, 8},
    {AArch64::FMINPv2f32, true, false, PairwiseKind::Vector, 32, 2},
    {AArch64::FMINPv4f32, true, false, PairwiseKind::Vector, 32, 4},
    {AArch64::FMINPv2f64, true, false, PairwiseKind::Vector, 64, 2},
    {AArch64::FMINPv2i16p, true, false, PairwiseKind::ScalarPair, 16, 2},
    {AArch64::FMINPv2i32p, true, false, PairwiseKind::ScalarPair, 32, 2},
    {AArch64::FMINPv2i64p, true, false, PairwiseKind::ScalarPair, 64, 2},
    {AArch64::FMINVv4i16v, true, false, PairwiseKind::Across, 16, 4},
    {AArch64::FMINVv8i16v, true, false, PairwiseKind::Across, 16, 8},
    {AArch64::FMINVv4i32v, true, false, PairwiseKind::Across, 32, 4},
    {AArch64::FMAXPv4f16, false, false, PairwiseKind::Vector, 16, 4},
    {AArch64::FMAXPv8f16, false, false, PairwiseKind::Vector, 16, 8},
    {AArch64::FMAXPv2f32, false, false, PairwiseKind::Vector, 32, 2},
    {AArch64::FMAXPv4f32, false, false, PairwiseKind::Vector, 32, 4},
    {AArch64::FMAXPv2f64, false, false, PairwiseKind::Vector, 64, 2},
    {AArch64::FMAXPv2i16p, false, false, PairwiseKind::ScalarPair, 16, 2},
    {AArch64::FMAXPv2i32p, false, false, PairwiseKind::ScalarPair, 32, 2},
    {AArch64::FMAXPv2i64p, false, false, PairwiseKind::ScalarPair, 64, 2},
    {AArch64::FMAXVv4i16v, false, false, PairwiseKind::Across, 16, 4},
    {AArch64::FMAXVv8i16v, false, false, PairwiseKind::Across, 16, 8},
    {AArch64::FMAXVv4i32v, false, false, PairwiseKind::Across, 32, 4},
    {AArch64::FMINNMPv4f16, true, true, PairwiseKind::Vector, 16, 4},
    {AArch64::FMINNMPv8f16, true, true, PairwiseKind::Vector, 16, 8},
    {AArch64::FMINNMPv2f32, true, true, PairwiseKind::Vector, 32, 2},
    {AArch64::FMINNMPv4f32, true, true, PairwiseKind::Vector, 32, 4},
    {AArch64::FMINNMPv2f64, true, true, PairwiseKind::Vector, 64, 2},
    {AArch64::FMINNMPv2i16p, true, true, PairwiseKind::ScalarPair, 16, 2},
    {AArch64::FMINNMPv2i32p, true, true, PairwiseKind::ScalarPair, 32, 2},
    {AArch64::FMINNMPv2i64p, true, true, PairwiseKind::ScalarPair, 64, 2},
    {AArch64::FMINNMVv4i16v, true, true, PairwiseKind::Across, 16, 4},
    {AArch64::FMINNMVv8i16v, true, true, PairwiseKind::Across, 16, 8},
    {AArch64::FMINNMVv4i32v, true, true, PairwiseKind::Across, 32, 4},
    {AArch64::FMAXNMPv4f16, false, true, PairwiseKind::Vector, 16, 4},
    {AArch64::FMAXNMPv8f16, false, true, PairwiseKind::Vector, 16, 8},
    {AArch64::FMAXNMPv2f32, false, true, PairwiseKind::Vector, 32, 2},
    {AArch64::FMAXNMPv4f32, false, true, PairwiseKind::Vector, 32, 4},
    {AArch64::FMAXNMPv2f64, false, true, PairwiseKind::Vector, 64, 2},
    {AArch64::FMAXNMPv2i16p, false, true, PairwiseKind::ScalarPair, 16, 2},
    {AArch64::FMAXNMPv2i32p, false, true, PairwiseKind::ScalarPair, 32, 2},
    {AArch64::FMAXNMPv2i64p, false, true, PairwiseKind::ScalarPair, 64, 2},
    {AArch64::FMAXNMVv4i16v, false, true, PairwiseKind::Across, 16, 4},
    {AArch64::FMAXNMVv8i16v, false, true, PairwiseKind::Across, 16, 8},
    {AArch64::FMAXNMVv4i32v, false, true, PairwiseKind::Across, 32, 4},
};

} // namespace

void arm2llvm::lift_fminmax(unsigned opcode) {
  auto &info = lookupOpcode(fminmaxInfos, opcode);
  Value *a, *b;
  if (info.scalar) {
    a = readFromFPOperand(1);
    b = readFromFPOperand(2);
  } else {
    a = readFromVecOperand(1, info.eltSize, info.numElts,
                           /*isUpperHalf=*/false, /*isFP=*/true);
    b = readFromVecOperand(2, info.eltSize, info.numElts,
                           /*isUpperHalf=*/false, /*isFP=*/true);
  }
  updateOutputReg(createArmFPMinMax(a, b, info.isMin, info.isNum));
}

// Pairwise and across-vector forms of FMIN, FMAX, FMINNM, and FMAXNM. These
// apply the same FPMin/FPMax/FPMinNum/FPMaxNum functions as the scalar
// instructions, so they use createArmFPMinMax too, and keep the operand order
// of the Arm pseudocode, which determines which NaN is returned.
void arm2llvm::lift_fminmax_pairwise(unsigned opcode) {
  auto &info = lookupOpcode(fminmaxPairwiseInfos, opcode);
  bool isMin = info.isMin, isNum = info.isNum;
  unsigned eltSize = info.eltSize, numElts = info.numElts;

  // the even-numbered and odd-numbered lanes of a vector of n lanes
  auto evens = [&](Value *v, Value *w, unsigned n) {
    SmallVector<int, 8> mask;
    for (unsigned i = 0; i < n; i += 2)
      mask.push_back(i);
    return w ? createShuffleVector(v, w, mask) : createShuffleVector(v, mask);
  };
  auto odds = [&](Value *v, Value *w, unsigned n) {
    SmallVector<int, 8> mask;
    for (unsigned i = 1; i < n; i += 2)
      mask.push_back(i);
    return w ? createShuffleVector(v, w, mask) : createShuffleVector(v, mask);
  };

  Value *v = readFromVecOperand(1, eltSize, numElts, /*isUpperHalf=*/false,
                                /*isFP=*/true);
  switch (info.kind) {
  case PairwiseKind::Vector: {
    auto b = readFromVecOperand(2, eltSize, numElts, /*isUpperHalf=*/false,
                                /*isFP=*/true);
    updateOutputReg(createArmFPMinMax(evens(v, b, 2 * numElts),
                                      odds(v, b, 2 * numElts), isMin, isNum));
    break;
  }
  case PairwiseKind::ScalarPair:
    updateOutputReg(createArmFPMinMax(createExtractElement(v, 0),
                                      createExtractElement(v, 1), isMin,
                                      isNum));
    break;
  // FPReduce splits the vector into halves, reduces each, and combines them
  // as op(lo, hi); for a power-of-two number of lanes, that is the same as
  // repeatedly combining adjacent lanes, lower lane first
  case PairwiseKind::Across:
    for (; numElts > 1; numElts /= 2)
      v = createArmFPMinMax(evens(v, nullptr, numElts),
                            odds(v, nullptr, numElts), isMin, isNum);
    updateOutputReg(createExtractElement(v, 0));
    break;
  }
}

void arm2llvm::lift_fabs() {
  auto a = readFromFPOperand(1);
  auto res = createFAbs(a);
  updateOutputReg(res);
}

void arm2llvm::lift_fmov_2(unsigned opcode) {
  auto imm = getImm(1);
  assert(imm <= 256);
  int w = opcode == AArch64::FMOVHi   ? 16
          : opcode == AArch64::FMOVSi ? 32
                                      : 64;
  auto floatVal = getUnsignedIntConst(VFPExpandImm(imm, w), 64);
  updateOutputReg(floatVal);
}

void arm2llvm::lift_fmov_1() {
  auto v = readFromOperand(1);
  updateOutputReg(v);
}

// FMOV (general) with rmode 01 moves between a GPR and Vpart(n, 1), the
// top 64 bits of a 128-bit register. Writing that part inserts into the
// top half and keeps the bottom half (the Vpart setter)
void arm2llvm::lift_fmov_high(unsigned opcode) {
  auto vecTy = getVecTy(64, 2);
  if (opcode == AArch64::FMOVDXHighr) {
    // fmov Xd, Vn.d[1]
    assert(getImm(2) == 1);
    auto v = readFromRegTyped(CurInst->getOperand(1).getReg(), vecTy);
    updateOutputReg(createExtractElement(v, 1));
  } else {
    // fmov Vd.d[1], Xn
    assert(opcode == AArch64::FMOVXDHighr && getImm(2) == 1);
    auto v = readFromRegTyped(CurInst->getOperand(0).getReg(), vecTy);
    updateOutputReg(createInsertElement(v, readFromOperand(1), 1));
  }
}

// fmov between a half-precision register and a GPR moves the low 16 bits;
// either way the rest of the destination is zeroed
void arm2llvm::lift_fmov_half() {
  auto v = readFromOperand(1);
  auto dstSize = getOperandRegSize(0);
  if (getBitWidth(v) > dstSize)
    v = createTrunc(v, getIntTy(dstSize));
  updateOutputReg(v);
}

void arm2llvm::lift_frint(unsigned opcode) {
  char kind;
  switch (opcode) {
#define FRINT(K)                                                               \
  case AArch64::FRINT##K##Hr:                                                  \
  case AArch64::FRINT##K##Sr:                                                  \
  case AArch64::FRINT##K##Dr:                                                  \
    kind = #K[0];                                                              \
    break;
    FRINT(A)
    FRINT(I)
    FRINT(M)
    FRINT(N)
    FRINT(P)
    FRINT(X)
    FRINT(Z)
#undef FRINT
  default:
    assert(false);
    return;
  }
  updateOutputReg(armRoundInt(readFromFPOperand(1), kind));
}

// FPRoundInt, lane-wise on a vector. FRINTA rounds ties away from zero,
// FRINTM down, FRINTN to even, FRINTP up, and FRINTZ toward zero; FRINTI and
// FRINTX use FPCR's rounding mode, which we assume is RNE (FRINTX also
// raises inexact, which isn't modeled). a NaN goes through FPProcessNaN,
// where LLVM would leave the NaN result unspecified
Value *arm2llvm::armRoundInt(Value *v, char kind) {
  Intrinsic::ID IID;
  switch (kind) {
  case 'A':
    IID = Intrinsic::round;
    break;
  case 'M':
    IID = Intrinsic::floor;
    break;
  case 'N':
    IID = Intrinsic::roundeven;
    break;
  case 'P':
    IID = Intrinsic::ceil;
    break;
  case 'Z':
    IID = Intrinsic::trunc;
    break;
  case 'I':
    IID = Intrinsic::nearbyint;
    break;
  case 'X':
    IID = Intrinsic::rint;
    break;
  default:
    assert(false);
    return nullptr;
  }
  auto *decl =
      Intrinsic::getOrInsertDeclaration(LiftedModule, IID, v->getType());
  Value *res = CallInst::Create(decl, {v}, nextName(), LLVMBB);
  return createSelect(createIsFPClass(v, fcNan), armQuietNaN(v), res);
}

void arm2llvm::lift_fcvt_4() {
  auto &op0 = CurInst->getOperand(0);
  auto &op1 = CurInst->getOperand(1);
  assert(op0.isReg() && op1.isReg());

  auto op0Size = getRegSize(op0.getReg());
  auto op1Size = getRegSize(op1.getReg());

  auto fTy = getFPType(op0Size);
  auto fp_val = readFromFPOperand(1);

  // FPConvert: a NaN goes through FPConvertNaN; anything else is rounded,
  // with FPCR's rounding mode, which we assume is RNE
  Value *converted =
      op0Size < op1Size ? createFPTrunc(fp_val, fTy) : createFPExt(fp_val, fTy);
  converted = createSelect(createIsFPClass(fp_val, fcNan),
                           armConvertNaN(fp_val, fTy), converted);

  updateOutputReg(converted);
}

// FPConvert with FPRounding_ODD, as FCVTXN uses it, assuming FPCR.AH is
// clear: a finite value is rounded toward zero, which turns an overflow
// into the largest normal number, and then if the result is inexact its
// least significant bit is set. infinities, zeros, and NaNs are handled as
// in any other FPConvert. op and dstTy may be vectors
Value *arm2llvm::armConvertRoundOdd(Value *op, Type *dstTy) {
  return createSelect(createIsFPClass(op, fcNan), armConvertNaN(op, dstTy),
                      createRoundOddTrunc(op, dstTy));
}

// FCVTXN Sd, Dn
void arm2llvm::lift_fcvtxn() {
  auto *v = readFromFPOperand(1);
  updateOutputReg(armConvertRoundOdd(v, getFPType(32)));
}

/*
 * FCVTL{2}, FCVTN{2}, and FCVTXN{2}: FPConvert on each element, as in
 * lift_fcvt_4() and lift_fcvtxn(). FCVTL reads Vpart[n, part], where part
 * 1 (FCVTL2) is the upper 64 bits; FCVTN and FCVTXN write Vpart[d, part],
 * where part 0 zeroes the upper 64 bits and part 1 (the "2" forms, whose
 * Vd is tied) keeps the lower 64 bits. 16-bit elements are IEEE half,
 * since we assume FPCR.AHP is clear
 */
// BFCVT Hd, Sn: FPConvertBF, which rounds with FPCR's rounding mode (assumed
// RNE) and keeps subnormals (FPCR.FZ clear), like fptrunc; a NaN goes
// through FPConvertNaN, which keeps the sign and the top of the payload
void arm2llvm::lift_bfcvt() {
  auto *src = readFromFPOperand(1);
  auto *bfTy = getFPType(16, FPFormat::BFloat);
  Value *res = createFPTrunc(src, bfTy);
  res = createSelect(createIsFPClass(src, fcNan), armConvertNaN(src, bfTy),
                     res);
  updateOutputReg(res);
}

void arm2llvm::lift_fcvt_vec(unsigned opcode) {
  unsigned srcBits, dstBits;
  bool part1 = false, roundOdd = false;
  FPFormat dstFmt = FPFormat::IEEE;
  switch (opcode) {
  // BFCVTN and BFCVTN2: FPConvertBF in each lane, which is an ordinary
  // conversion to bfloat (with FPCR.AH and FPCR.FZ clear)
  case AArch64::BFCVTN2:
    part1 = true;
    [[fallthrough]];
  case AArch64::BFCVTN:
    srcBits = 32;
    dstBits = 16;
    dstFmt = FPFormat::BFloat;
    break;
  case AArch64::FCVTLv8i16:
    part1 = true;
    [[fallthrough]];
  case AArch64::FCVTLv4i16:
    srcBits = 16;
    dstBits = 32;
    break;
  case AArch64::FCVTLv4i32:
    part1 = true;
    [[fallthrough]];
  case AArch64::FCVTLv2i32:
    srcBits = 32;
    dstBits = 64;
    break;
  case AArch64::FCVTNv8i16:
    part1 = true;
    [[fallthrough]];
  case AArch64::FCVTNv4i16:
    srcBits = 32;
    dstBits = 16;
    break;
  case AArch64::FCVTNv4i32:
    part1 = true;
    [[fallthrough]];
  case AArch64::FCVTNv2i32:
    srcBits = 64;
    dstBits = 32;
    break;
  case AArch64::FCVTXNv4f32:
    part1 = true;
    [[fallthrough]];
  case AArch64::FCVTXNv2f32:
    srcBits = 64;
    dstBits = 32;
    roundOdd = true;
    break;
  default:
    llvm_unreachable("lift_fcvt_vec(): unexpected opcode");
  }

  bool widen = dstBits > srcBits;
  // the narrowing "2" forms are tied: Vd is operand 1 as well as 0
  unsigned srcIdx = (!widen && part1) ? 2 : 1;
  // the 64 bits of input that are converted
  unsigned n = widen ? 64 / srcBits : 128 / srcBits;
  // FCVTL2 reads the upper half of a Q register, FCVTL a D register
  Value *src = readFromVecOperand(srcIdx, srcBits, (widen && part1) ? 2 * n : n,
                                  widen && part1, /*isFP=*/true);
  auto *dstTy = getVecTy(dstBits, n, /*isFP=*/true, dstFmt);

  Value *res;
  if (roundOdd) {
    res = armConvertRoundOdd(src, dstTy);
  } else {
    // rounded with FPCR's rounding mode, which we assume is RNE
    res = widen ? createFPExt(src, dstTy) : createFPTrunc(src, dstTy);
    res = createSelect(createIsFPClass(src, fcNan), armConvertNaN(src, dstTy),
                       res);
  }

  if (!widen && part1) {
    auto *dst = createBitCast(readFromOperand(0), getVecTy(64, 2));
    res = createInsertElement(dst, createBitCast(res, getIntTy(64)), 1);
  }
  updateOutputReg(res);
}

namespace {

// how an FCVT<r>{S,U} instruction rounds before converting
enum class FPToIntRounding { TiesAway, TiesEven, Floor, Ceil, Zero };

// the shape of an FP/integer conversion: numElts == 0 means a scalar,
// whose widths come from its registers; fixed means that the last operand
// is fbits, the number of fraction bits of a fixed-point integer
struct ConvShape {
  unsigned eltSize = 0, numElts = 0;
  bool fixed = false;
};

ConvShape convShape(unsigned opcode) {
  switch (opcode) {
#define VEC(R, S)                                                              \
  case AArch64::FCVT##R##S##v4f16:                                             \
    return {16, 4, false};                                                     \
  case AArch64::FCVT##R##S##v8f16:                                             \
    return {16, 8, false};                                                     \
  case AArch64::FCVT##R##S##v2f32:                                             \
    return {32, 2, false};                                                     \
  case AArch64::FCVT##R##S##v4f32:                                             \
    return {32, 4, false};                                                     \
  case AArch64::FCVT##R##S##v2f64:                                             \
    return {64, 2, false};
    VEC(A, S)
    VEC(A, U)
    VEC(N, S)
    VEC(N, U)
    VEC(M, S)
    VEC(M, U)
    VEC(P, S)
    VEC(P, U)
    VEC(Z, S)
    VEC(Z, U)
#undef VEC
#define VEC(OP)                                                                \
  case AArch64::OP##v4f16:                                                     \
    return {16, 4, false};                                                     \
  case AArch64::OP##v8f16:                                                     \
    return {16, 8, false};                                                     \
  case AArch64::OP##v2f32:                                                     \
    return {32, 2, false};                                                     \
  case AArch64::OP##v4f32:                                                     \
    return {32, 4, false};                                                     \
  case AArch64::OP##v2f64:                                                     \
    return {64, 2, false};                                                     \
  case AArch64::OP##v4i16_shift:                                               \
    return {16, 4, true};                                                      \
  case AArch64::OP##v8i16_shift:                                               \
    return {16, 8, true};                                                      \
  case AArch64::OP##v2i32_shift:                                               \
    return {32, 2, true};                                                      \
  case AArch64::OP##v4i32_shift:                                               \
    return {32, 4, true};                                                      \
  case AArch64::OP##v2i64_shift:                                               \
    return {64, 2, true};                                                      \
  case AArch64::OP##s:                                                         \
  case AArch64::OP##d:                                                         \
  case AArch64::OP##SWHri:                                                     \
  case AArch64::OP##SXHri:                                                     \
  case AArch64::OP##SWSri:                                                     \
  case AArch64::OP##SWDri:                                                     \
  case AArch64::OP##SXSri:                                                     \
  case AArch64::OP##SXDri:                                                     \
    return {0, 0, true};
    VEC(SCVTF)
    VEC(UCVTF)
#undef VEC
  case AArch64::FCVTZSv4i16_shift:
  case AArch64::FCVTZUv4i16_shift:
    return {16, 4, true};
  case AArch64::FCVTZSv8i16_shift:
  case AArch64::FCVTZUv8i16_shift:
    return {16, 8, true};
  case AArch64::FCVTZSv2i32_shift:
  case AArch64::FCVTZUv2i32_shift:
    return {32, 2, true};
  case AArch64::FCVTZSv4i32_shift:
  case AArch64::FCVTZUv4i32_shift:
    return {32, 4, true};
  case AArch64::FCVTZSv2i64_shift:
  case AArch64::FCVTZUv2i64_shift:
    return {64, 2, true};
  case AArch64::FCVTZSs:
  case AArch64::FCVTZSd:
  case AArch64::FCVTZUs:
  case AArch64::FCVTZUd:
  case AArch64::FCVTZSSWHri:
  case AArch64::FCVTZSSWSri:
  case AArch64::FCVTZSSWDri:
  case AArch64::FCVTZSSXHri:
  case AArch64::FCVTZSSXSri:
  case AArch64::FCVTZSSXDri:
  case AArch64::FCVTZUSWHri:
  case AArch64::FCVTZUSWSri:
  case AArch64::FCVTZUSWDri:
  case AArch64::FCVTZUSXHri:
  case AArch64::FCVTZUSXSri:
  case AArch64::FCVTZUSXDri:
    return {0, 0, true};
  default:
    return {0, 0, false};
  }
}

} // namespace

// FCVT{A,N,M,P,Z}{S,U}: FP to integer, in every form: to a GPR, scalar in
// a SIMD register, vector, and (for FCVTZ only) to fixed point. FPToFixed
// rounds the exact value op * 2^fbits with the instruction's own rounding
// mode, which is never FPCR's, and then saturates; a NaN becomes zero.
// scaling by 2^fbits is exact in float and double unless it overflows,
// and then the result saturates anyway
void arm2llvm::lift_fp_to_int(unsigned opcode) {
  FPToIntRounding rm;
  bool isSigned;
  switch (opcode) {
#define CVT(R, S, MODE, SIGNED)                                                \
  case AArch64::FCVT##R##S##UWHr:                                              \
  case AArch64::FCVT##R##S##UWSr:                                              \
  case AArch64::FCVT##R##S##UWDr:                                              \
  case AArch64::FCVT##R##S##UXHr:                                              \
  case AArch64::FCVT##R##S##UXSr:                                              \
  case AArch64::FCVT##R##S##UXDr:                                              \
  case AArch64::FCVT##R##S##v1f16:                                             \
  case AArch64::FCVT##R##S##v1i32:                                             \
  case AArch64::FCVT##R##S##v1i64:                                             \
  case AArch64::FCVT##R##S##v4f16:                                             \
  case AArch64::FCVT##R##S##v8f16:                                             \
  case AArch64::FCVT##R##S##v2f32:                                             \
  case AArch64::FCVT##R##S##v4f32:                                             \
  case AArch64::FCVT##R##S##v2f64:                                             \
    rm = FPToIntRounding::MODE;                                                \
    isSigned = SIGNED;                                                         \
    break;
    CVT(A, S, TiesAway, true)
    CVT(A, U, TiesAway, false)
    CVT(N, S, TiesEven, true)
    CVT(N, U, TiesEven, false)
    CVT(M, S, Floor, true)
    CVT(M, U, Floor, false)
    CVT(P, S, Ceil, true)
    CVT(P, U, Ceil, false)
    CVT(Z, S, Zero, true)
    CVT(Z, U, Zero, false)
#undef CVT
  case AArch64::FCVTZSv4i16_shift:
  case AArch64::FCVTZSv8i16_shift:
  case AArch64::FCVTZSv2i32_shift:
  case AArch64::FCVTZSv4i32_shift:
  case AArch64::FCVTZSv2i64_shift:
  case AArch64::FCVTZSs:
  case AArch64::FCVTZSd:
  case AArch64::FCVTZSSWHri:
  case AArch64::FCVTZSSWSri:
  case AArch64::FCVTZSSWDri:
  case AArch64::FCVTZSSXHri:
  case AArch64::FCVTZSSXSri:
  case AArch64::FCVTZSSXDri:
    rm = FPToIntRounding::Zero;
    isSigned = true;
    break;
  case AArch64::FCVTZUv4i16_shift:
  case AArch64::FCVTZUv8i16_shift:
  case AArch64::FCVTZUv2i32_shift:
  case AArch64::FCVTZUv4i32_shift:
  case AArch64::FCVTZUv2i64_shift:
  case AArch64::FCVTZUs:
  case AArch64::FCVTZUd:
  case AArch64::FCVTZUSWHri:
  case AArch64::FCVTZUSWSri:
  case AArch64::FCVTZUSWDri:
  case AArch64::FCVTZUSXHri:
  case AArch64::FCVTZUSXSri:
  case AArch64::FCVTZUSXDri:
    rm = FPToIntRounding::Zero;
    isSigned = false;
    break;
  default:
    assert(false);
    return;
  }

  auto shape = convShape(opcode);
  Value *v;
  Type *intTy;
  if (shape.numElts != 0) {
    v = readFromVecOperand(1, shape.eltSize, shape.numElts, false, true);
    intTy = getVecTy(shape.eltSize, shape.numElts);
  } else {
    v = readFromFPOperand(1);
    intTy = getIntTy(getOperandRegSize(0));
  }

  if (shape.fixed) {
    auto fbits = getImm(2);
    assert(fbits >= 1 && fbits <= 64);
    // in half, the scaling can overflow when the exact product fits the
    // integer (1.0 * 2^20 to a W register), so scale in float, which holds
    // every half times 2^fbits exactly
    if (v->getType()->getScalarSizeInBits() == 16)
      v = createFPExt(v, v->getType()->getWithNewType(getFPType(32)));
    v = createFMul(v, ConstantFP::get(v->getType(), std::ldexp(1.0, fbits)));
  }

  Intrinsic::ID IID = Intrinsic::not_intrinsic;
  switch (rm) {
  case FPToIntRounding::TiesAway:
    IID = Intrinsic::round;
    break;
  case FPToIntRounding::TiesEven:
    IID = Intrinsic::roundeven;
    break;
  case FPToIntRounding::Floor:
    IID = Intrinsic::floor;
    break;
  case FPToIntRounding::Ceil:
    IID = Intrinsic::ceil;
    break;
  case FPToIntRounding::Zero:
    // fpto[su]i.sat rounds toward zero itself
    break;
  }
  if (IID != Intrinsic::not_intrinsic) {
    auto *decl =
        Intrinsic::getOrInsertDeclaration(LiftedModule, IID, v->getType());
    v = CallInst::Create(decl, {v}, nextName(), LLVMBB);
  }

  auto converted =
      isSigned ? createFPToSI_sat(v, intTy) : createFPToUI_sat(v, intTy);
  updateOutputReg(converted);
}

// {S,U}CVTF: integer to FP, in every form: from a GPR, scalar in a SIMD
// register, vector, and from fixed point. FixedToFP rounds the exact value
// op / 2^fbits once, using FPCR's rounding mode, which we assume is RNE.
// converting op first and then scaling is the same thing: a nonzero result
// of the conversion has magnitude at least 1, and fbits <= 64, so scaling
// it can't produce a subnormal and is exact, in float and double
void arm2llvm::lift_int_to_fp(unsigned opcode) {
  bool isSigned;
  switch (opcode) {
#define CVT(OP, SIGNED)                                                        \
  case AArch64::OP##UWHri:                                                     \
  case AArch64::OP##UWSri:                                                     \
  case AArch64::OP##UWDri:                                                     \
  case AArch64::OP##UXHri:                                                     \
  case AArch64::OP##UXSri:                                                     \
  case AArch64::OP##UXDri:                                                     \
  case AArch64::OP##SWHri:                                                     \
  case AArch64::OP##SWSri:                                                     \
  case AArch64::OP##SWDri:                                                     \
  case AArch64::OP##SXHri:                                                     \
  case AArch64::OP##SXSri:                                                     \
  case AArch64::OP##SXDri:                                                     \
  case AArch64::OP##v1i16:                                                     \
  case AArch64::OP##v1i32:                                                     \
  case AArch64::OP##v1i64:                                                     \
  case AArch64::OP##s:                                                         \
  case AArch64::OP##d:                                                         \
  case AArch64::OP##v4f16:                                                     \
  case AArch64::OP##v8f16:                                                     \
  case AArch64::OP##v2f32:                                                     \
  case AArch64::OP##v4f32:                                                     \
  case AArch64::OP##v2f64:                                                     \
  case AArch64::OP##v4i16_shift:                                               \
  case AArch64::OP##v8i16_shift:                                               \
  case AArch64::OP##v2i32_shift:                                               \
  case AArch64::OP##v4i32_shift:                                               \
  case AArch64::OP##v2i64_shift:                                               \
    isSigned = SIGNED;                                                         \
    break;
    CVT(SCVTF, true)
    CVT(UCVTF, false)
#undef CVT
  default:
    assert(false);
    return;
  }

  auto shape = convShape(opcode);
  Value *v;
  Type *fTy;
  if (shape.numElts != 0) {
    v = readFromVecOperand(1, shape.eltSize, shape.numElts);
    fTy = getVecTy(shape.eltSize, shape.numElts, true);
  } else {
    v = readFromOperand(1);
    fTy = getFPType(getOperandRegSize(0));
  }

  // that argument fails for half: 2^-16 is subnormal there, and an
  // integer such as 100000 overflows half before it is scaled down. so a
  // fixed-point half is converted exactly, in a type wide enough to hold
  // the integer, scaled exactly there, and then rounded once to half:
  // float for 16-bit lanes, double for W, and fp128 for X
  Type *wideTy = fTy;
  if (shape.fixed && fTy->getScalarSizeInBits() == 16) {
    unsigned intBits = v->getType()->getScalarSizeInBits();
    Type *eTy = intBits == 16   ? getFPType(32)
                : intBits == 32 ? getFPType(64)
                                : Type::getFP128Ty(Ctx);
    wideTy = fTy->getWithNewType(eTy);
  }

  Value *converted =
      isSigned ? createSIToFP(v, wideTy) : createUIToFP(v, wideTy);

  if (shape.fixed) {
    auto fbits = getImm(2);
    assert(fbits >= 1 && fbits <= 64);
    converted = createFMul(converted,
                           ConstantFP::get(wideTy, std::ldexp(1.0, -fbits)));
    if (wideTy != fTy)
      converted = createFPTrunc(converted, fTy);
  }

  updateOutputReg(converted);
}

void arm2llvm::lift_fneg() {
  auto fVal = readFromFPOperand(1);
  auto res = createFNeg(fVal);
  updateOutputReg(res);
}
