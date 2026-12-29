#include "backend_tv/arm2llvm.h"

#include "Target/AArch64/MCTargetDesc/AArch64MCAsmInfo.h"

using namespace lifter;
using namespace llvm;

namespace {

// FCMEQ, FCMGE, FCMGT, FCMLE, FCMLT, FACGE, FACGT. isAbs compares FPAbs of
// both operands (FACGE, FACGT); vsZero compares with zero (the "rz"
// forms). a scalar form compares one lane, as wide as its registers
struct FCmInfo {
  unsigned opcode;
  FCmpInst::Predicate pred;
  bool isAbs;
  bool vsZero;
  bool scalar;
  unsigned eltSize;
  unsigned numElts;
};

const FCmInfo fcmInfos[] = {
    {AArch64::FACGE16, FCmpInst::FCMP_OGE, true, false, true, 16, 1},
    {AArch64::FACGE32, FCmpInst::FCMP_OGE, true, false, true, 32, 1},
    {AArch64::FACGE64, FCmpInst::FCMP_OGE, true, false, true, 64, 1},
    {AArch64::FACGEv2f32, FCmpInst::FCMP_OGE, true, false, false, 32, 2},
    {AArch64::FACGEv2f64, FCmpInst::FCMP_OGE, true, false, false, 64, 2},
    {AArch64::FACGEv4f16, FCmpInst::FCMP_OGE, true, false, false, 16, 4},
    {AArch64::FACGEv4f32, FCmpInst::FCMP_OGE, true, false, false, 32, 4},
    {AArch64::FACGEv8f16, FCmpInst::FCMP_OGE, true, false, false, 16, 8},
    {AArch64::FACGT16, FCmpInst::FCMP_OGT, true, false, true, 16, 1},
    {AArch64::FACGT32, FCmpInst::FCMP_OGT, true, false, true, 32, 1},
    {AArch64::FACGT64, FCmpInst::FCMP_OGT, true, false, true, 64, 1},
    {AArch64::FACGTv2f32, FCmpInst::FCMP_OGT, true, false, false, 32, 2},
    {AArch64::FACGTv2f64, FCmpInst::FCMP_OGT, true, false, false, 64, 2},
    {AArch64::FACGTv4f16, FCmpInst::FCMP_OGT, true, false, false, 16, 4},
    {AArch64::FACGTv4f32, FCmpInst::FCMP_OGT, true, false, false, 32, 4},
    {AArch64::FACGTv8f16, FCmpInst::FCMP_OGT, true, false, false, 16, 8},
    {AArch64::FCMEQ16, FCmpInst::FCMP_OEQ, false, false, true, 16, 1},
    {AArch64::FCMEQ32, FCmpInst::FCMP_OEQ, false, false, true, 32, 1},
    {AArch64::FCMEQ64, FCmpInst::FCMP_OEQ, false, false, true, 64, 1},
    {AArch64::FCMEQv1i16rz, FCmpInst::FCMP_OEQ, false, true, true, 16, 1},
    {AArch64::FCMEQv1i32rz, FCmpInst::FCMP_OEQ, false, true, true, 32, 1},
    {AArch64::FCMEQv1i64rz, FCmpInst::FCMP_OEQ, false, true, true, 64, 1},
    {AArch64::FCMEQv2f32, FCmpInst::FCMP_OEQ, false, false, false, 32, 2},
    {AArch64::FCMEQv2f64, FCmpInst::FCMP_OEQ, false, false, false, 64, 2},
    {AArch64::FCMEQv2i32rz, FCmpInst::FCMP_OEQ, false, true, false, 32, 2},
    {AArch64::FCMEQv2i64rz, FCmpInst::FCMP_OEQ, false, true, false, 64, 2},
    {AArch64::FCMEQv4f16, FCmpInst::FCMP_OEQ, false, false, false, 16, 4},
    {AArch64::FCMEQv4f32, FCmpInst::FCMP_OEQ, false, false, false, 32, 4},
    {AArch64::FCMEQv4i16rz, FCmpInst::FCMP_OEQ, false, true, false, 16, 4},
    {AArch64::FCMEQv4i32rz, FCmpInst::FCMP_OEQ, false, true, false, 32, 4},
    {AArch64::FCMEQv8f16, FCmpInst::FCMP_OEQ, false, false, false, 16, 8},
    {AArch64::FCMEQv8i16rz, FCmpInst::FCMP_OEQ, false, true, false, 16, 8},
    {AArch64::FCMGE16, FCmpInst::FCMP_OGE, false, false, true, 16, 1},
    {AArch64::FCMGE32, FCmpInst::FCMP_OGE, false, false, true, 32, 1},
    {AArch64::FCMGE64, FCmpInst::FCMP_OGE, false, false, true, 64, 1},
    {AArch64::FCMGEv1i16rz, FCmpInst::FCMP_OGE, false, true, true, 16, 1},
    {AArch64::FCMGEv1i32rz, FCmpInst::FCMP_OGE, false, true, true, 32, 1},
    {AArch64::FCMGEv1i64rz, FCmpInst::FCMP_OGE, false, true, true, 64, 1},
    {AArch64::FCMGEv2f32, FCmpInst::FCMP_OGE, false, false, false, 32, 2},
    {AArch64::FCMGEv2f64, FCmpInst::FCMP_OGE, false, false, false, 64, 2},
    {AArch64::FCMGEv2i32rz, FCmpInst::FCMP_OGE, false, true, false, 32, 2},
    {AArch64::FCMGEv2i64rz, FCmpInst::FCMP_OGE, false, true, false, 64, 2},
    {AArch64::FCMGEv4f16, FCmpInst::FCMP_OGE, false, false, false, 16, 4},
    {AArch64::FCMGEv4f32, FCmpInst::FCMP_OGE, false, false, false, 32, 4},
    {AArch64::FCMGEv4i16rz, FCmpInst::FCMP_OGE, false, true, false, 16, 4},
    {AArch64::FCMGEv4i32rz, FCmpInst::FCMP_OGE, false, true, false, 32, 4},
    {AArch64::FCMGEv8f16, FCmpInst::FCMP_OGE, false, false, false, 16, 8},
    {AArch64::FCMGEv8i16rz, FCmpInst::FCMP_OGE, false, true, false, 16, 8},
    {AArch64::FCMGT16, FCmpInst::FCMP_OGT, false, false, true, 16, 1},
    {AArch64::FCMGT32, FCmpInst::FCMP_OGT, false, false, true, 32, 1},
    {AArch64::FCMGT64, FCmpInst::FCMP_OGT, false, false, true, 64, 1},
    {AArch64::FCMGTv1i16rz, FCmpInst::FCMP_OGT, false, true, true, 16, 1},
    {AArch64::FCMGTv1i32rz, FCmpInst::FCMP_OGT, false, true, true, 32, 1},
    {AArch64::FCMGTv1i64rz, FCmpInst::FCMP_OGT, false, true, true, 64, 1},
    {AArch64::FCMGTv2f32, FCmpInst::FCMP_OGT, false, false, false, 32, 2},
    {AArch64::FCMGTv2f64, FCmpInst::FCMP_OGT, false, false, false, 64, 2},
    {AArch64::FCMGTv2i32rz, FCmpInst::FCMP_OGT, false, true, false, 32, 2},
    {AArch64::FCMGTv2i64rz, FCmpInst::FCMP_OGT, false, true, false, 64, 2},
    {AArch64::FCMGTv4f16, FCmpInst::FCMP_OGT, false, false, false, 16, 4},
    {AArch64::FCMGTv4f32, FCmpInst::FCMP_OGT, false, false, false, 32, 4},
    {AArch64::FCMGTv4i16rz, FCmpInst::FCMP_OGT, false, true, false, 16, 4},
    {AArch64::FCMGTv4i32rz, FCmpInst::FCMP_OGT, false, true, false, 32, 4},
    {AArch64::FCMGTv8f16, FCmpInst::FCMP_OGT, false, false, false, 16, 8},
    {AArch64::FCMGTv8i16rz, FCmpInst::FCMP_OGT, false, true, false, 16, 8},
    {AArch64::FCMLEv1i16rz, FCmpInst::FCMP_OLE, false, true, true, 16, 1},
    {AArch64::FCMLEv1i32rz, FCmpInst::FCMP_OLE, false, true, true, 32, 1},
    {AArch64::FCMLEv1i64rz, FCmpInst::FCMP_OLE, false, true, true, 64, 1},
    {AArch64::FCMLEv2i32rz, FCmpInst::FCMP_OLE, false, true, false, 32, 2},
    {AArch64::FCMLEv2i64rz, FCmpInst::FCMP_OLE, false, true, false, 64, 2},
    {AArch64::FCMLEv4i16rz, FCmpInst::FCMP_OLE, false, true, false, 16, 4},
    {AArch64::FCMLEv4i32rz, FCmpInst::FCMP_OLE, false, true, false, 32, 4},
    {AArch64::FCMLEv8i16rz, FCmpInst::FCMP_OLE, false, true, false, 16, 8},
    {AArch64::FCMLTv1i16rz, FCmpInst::FCMP_OLT, false, true, true, 16, 1},
    {AArch64::FCMLTv1i32rz, FCmpInst::FCMP_OLT, false, true, true, 32, 1},
    {AArch64::FCMLTv1i64rz, FCmpInst::FCMP_OLT, false, true, true, 64, 1},
    {AArch64::FCMLTv2i32rz, FCmpInst::FCMP_OLT, false, true, false, 32, 2},
    {AArch64::FCMLTv2i64rz, FCmpInst::FCMP_OLT, false, true, false, 64, 2},
    {AArch64::FCMLTv4i16rz, FCmpInst::FCMP_OLT, false, true, false, 16, 4},
    {AArch64::FCMLTv4i32rz, FCmpInst::FCMP_OLT, false, true, false, 32, 4},
    {AArch64::FCMLTv8i16rz, FCmpInst::FCMP_OLT, false, true, false, 16, 8},
};

enum class VecFPOp {
  FABS,
  FNEG,
  FSQRT,
  FRINTA,
  FRINTI,
  FRINTM,
  FRINTN,
  FRINTP,
  FRINTX,
  FRINTZ,
  FADD,
  FSUB,
  FMUL,
  FDIV,
  FABD,
  FADDP,        // vector pairwise
  FADDP_SCALAR, // the sum of the source's two lanes
  FMLA,
  FMLS,
};

// indexed forms take their last source from a lane of a register
struct VecFPInfo {
  unsigned opcode;
  VecFPOp op;
  unsigned eltSize;
  unsigned numElts;
  bool indexed;
};

#define VEC_FP(OP)                                                             \
  {AArch64::OP##v4f16, VecFPOp::OP, 16, 4, false},                             \
      {AArch64::OP##v8f16, VecFPOp::OP, 16, 8, false},                         \
      {AArch64::OP##v2f32, VecFPOp::OP, 32, 2, false},                         \
      {AArch64::OP##v4f32, VecFPOp::OP, 32, 4, false}, {                       \
    AArch64::OP##v2f64, VecFPOp::OP, 64, 2, false                              \
  }
#define VEC_FP_INDEXED(OP)                                                     \
  {AArch64::OP##v4i16_indexed, VecFPOp::OP, 16, 4, true},                      \
      {AArch64::OP##v8i16_indexed, VecFPOp::OP, 16, 8, true},                  \
      {AArch64::OP##v2i32_indexed, VecFPOp::OP, 32, 2, true},                  \
      {AArch64::OP##v4i32_indexed, VecFPOp::OP, 32, 4, true}, {                \
    AArch64::OP##v2i64_indexed, VecFPOp::OP, 64, 2, true                       \
  }

const VecFPInfo vecFPInfos[] = {
    VEC_FP(FABS),
    VEC_FP(FNEG),
    VEC_FP(FSQRT),
    VEC_FP(FRINTA),
    VEC_FP(FRINTI),
    VEC_FP(FRINTM),
    VEC_FP(FRINTN),
    VEC_FP(FRINTP),
    VEC_FP(FRINTX),
    VEC_FP(FRINTZ),
    VEC_FP(FADD),
    VEC_FP(FSUB),
    VEC_FP(FMUL),
    VEC_FP(FDIV),
    VEC_FP(FABD),
    VEC_FP(FADDP),
    VEC_FP(FMLA),
    VEC_FP(FMLS),
    VEC_FP_INDEXED(FMUL),
    VEC_FP_INDEXED(FMLA),
    VEC_FP_INDEXED(FMLS),
    {AArch64::FADDPv2i16p, VecFPOp::FADDP_SCALAR, 16, 2, false},
    {AArch64::FADDPv2i32p, VecFPOp::FADDP_SCALAR, 32, 2, false},
    {AArch64::FADDPv2i64p, VecFPOp::FADDP_SCALAR, 64, 2, false},
};

#undef VEC_FP
#undef VEC_FP_INDEXED

} // namespace

// FCMEQ, FCMGE, FCMGT, and, against zero only, FCMLE and FCMLT; and FACGE
// and FACGT, which compare FPAbs of both operands. each lane becomes all
// ones or all zeros; a NaN compares false
void arm2llvm::lift_fcm(unsigned opcode) {
  auto &info = lookupOpcode(fcmInfos, opcode);
  unsigned eltSize = info.eltSize, numElts = info.numElts;
  Type *ty =
      info.scalar ? getFPType(eltSize) : getVecTy(eltSize, numElts, true);
  Type *intTy = info.scalar ? getIntTy(eltSize) : getVecTy(eltSize, numElts);
  Value *a = readFromRegTyped(CurInst->getOperand(1).getReg(), ty);
  Value *b = info.vsZero
                 ? Constant::getNullValue(ty)
                 : readFromRegTyped(CurInst->getOperand(2).getReg(), ty);
  if (info.isAbs) {
    a = createFAbs(a);
    b = createFAbs(b);
  }
  updateOutputReg(createSExt(createFCmp(info.pred, a, b), intTy));
}

void arm2llvm::lift_fmov_3(unsigned opcode) {
  // FP16: VFPExpandImm(imm8) at 16 bits, in every lane
  if (opcode == AArch64::FMOVv4f16_ns || opcode == AArch64::FMOVv8f16_ns) {
    unsigned numElts = opcode == AArch64::FMOVv4f16_ns ? 4 : 8;
    auto imm = getImm(1);
    assert(imm < 256);
    auto *bits = getElemSplat(numElts, 16, VFPExpandImm(imm, 16));
    updateOutputReg(createBitCast(bits, getVecTy(16, numElts, true)));
    return;
  }
  bool bitWidth128 = false;
  unsigned numElts, eltSize, op;
  switch (opcode) {
  case AArch64::FMOVv2f32_ns: {
    numElts = 2;
    eltSize = 32;
    bitWidth128 = false;
    op = 0;
    break;
  }
  case AArch64::FMOVv4f32_ns: {
    numElts = 4;
    eltSize = 32;
    bitWidth128 = true;
    op = 0;
    break;
  }
  case AArch64::FMOVv2f64_ns: {
    numElts = 2;
    eltSize = 64;
    bitWidth128 = true;
    op = 1;
    break;
  }
  default:
    assert(false);
  }
  unsigned cmode = 15;
  auto imm = getImm(1);
  assert(imm <= 256);
  auto expandedImm = AdvSIMDExpandImm(op, cmode, imm);
  Constant *expandedImmVal = getUnsignedIntConst(expandedImm, 64);
  if (bitWidth128) {
    // Create a 128-bit vector with the expanded immediate
    expandedImmVal = getElemSplat(2, 64, expandedImm);
  }

  auto result = createBitCast(expandedImmVal, getVecTy(eltSize, numElts, true));
  updateOutputReg(result);
}

// vector FP arithmetic, lane by lane, with the NaN results of the Arm
// pseudocode (FPCR.DN and FPCR.AH clear), as for the scalar instructions
void arm2llvm::lift_vec_fp(unsigned opcode) {
  auto &info = lookupOpcode(vecFPInfos, opcode);
  unsigned eltSize = info.eltSize, numElts = info.numElts;
  bool indexed = info.indexed;
  auto vec = [&](int idx) {
    return readFromVecOperand(idx, eltSize, numElts, /*isUpperHalf=*/false,
                              /*isFP=*/true);
  };
  // the by-element forms: lane imm of register operand reg, in every lane
  auto element = [&](int reg, int imm) {
    auto *elt = getIndexedFPElement(getImm(imm), eltSize,
                                    CurInst->getOperand(reg).getReg());
    auto *one = createInsertElement(
        PoisonValue::get(getVecTy(eltSize, numElts, /*FP=*/true)), elt, 0);
    return createShuffleVector(one, SmallVector<int, 8>(numElts, 0));
  };
  auto binop = [&](Value *a, Value *b, Instruction::BinaryOps op) {
    return armBinopNaNs(a, b, createBinop(a, b, op));
  };

  Value *res;
  switch (info.op) {
  case VecFPOp::FABS:
    res = createFAbs(vec(1));
    break;
  case VecFPOp::FNEG:
    res = createFNeg(vec(1));
    break;
  case VecFPOp::FSQRT:
    res = armSqrt(vec(1));
    break;
  case VecFPOp::FRINTA:
    res = armRoundInt(vec(1), 'A');
    break;
  case VecFPOp::FRINTI:
    res = armRoundInt(vec(1), 'I');
    break;
  case VecFPOp::FRINTM:
    res = armRoundInt(vec(1), 'M');
    break;
  case VecFPOp::FRINTN:
    res = armRoundInt(vec(1), 'N');
    break;
  case VecFPOp::FRINTP:
    res = armRoundInt(vec(1), 'P');
    break;
  case VecFPOp::FRINTX:
    res = armRoundInt(vec(1), 'X');
    break;
  case VecFPOp::FRINTZ:
    res = armRoundInt(vec(1), 'Z');
    break;
  case VecFPOp::FADD:
    res = binop(vec(1), vec(2), Instruction::FAdd);
    break;
  case VecFPOp::FSUB:
    res = binop(vec(1), vec(2), Instruction::FSub);
    break;
  case VecFPOp::FMUL:
    res = binop(vec(1), indexed ? element(2, 3) : vec(2), Instruction::FMul);
    break;
  case VecFPOp::FDIV:
    res = binop(vec(1), vec(2), Instruction::FDiv);
    break;
  case VecFPOp::FABD:
    // FPAbs(FPSub(a, b)), which clears the sign of a NaN too
    res = createFAbs(binop(vec(1), vec(2), Instruction::FSub));
    break;
  case VecFPOp::FADDP_SCALAR: {
    // scalar pairwise: the sum of the source's two lanes
    auto v = vec(1);
    res = binop(createExtractElement(v, 0), createExtractElement(v, 1),
                Instruction::FAdd);
    break;
  }
  case VecFPOp::FADDP: {
    // lane e adds lanes 2e and 2e+1 of the concatenation Vm:Vn
    SmallVector<int, 16> evens, odds;
    for (unsigned i = 0; i < 2 * numElts; i += 2) {
      evens.push_back(i);
      odds.push_back(i + 1);
    }
    auto a = vec(1), b = vec(2);
    res = binop(createShuffleVector(a, b, evens),
                createShuffleVector(a, b, odds), Instruction::FAdd);
    break;
  }
  case VecFPOp::FMLA:
  case VecFPOp::FMLS: {
    // FPMulAdd(Vd, Vn, Vm), with FPNeg applied to Vn's lane for FMLS;
    // operand 1 is the old Vd
    auto a = vec(2);
    if (info.op == VecFPOp::FMLS)
      a = createFNeg(a);
    res = armMulAdd(vec(1), a, indexed ? element(3, 4) : vec(3));
    break;
  }
  }
  updateOutputReg(res);
}
