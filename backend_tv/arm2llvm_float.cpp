#include "backend_tv/arm2llvm.h"

#include "Target/AArch64/MCTargetDesc/AArch64MCAsmInfo.h"

#include "llvm/ADT/FloatingPointMode.h"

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
  if (opcode == AArch64::FCMPSri || opcode == AArch64::FCMPDri ||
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

void arm2llvm::lift_fsqrt() {
  auto a = readFromFPOperand(1);
  auto res = createSQRT(a);
  updateOutputReg(res);
}

void arm2llvm::lift_fnm(unsigned opcode) {
  auto &op0 = CurInst->getOperand(0);
  auto &op1 = CurInst->getOperand(1);
  auto &op2 = CurInst->getOperand(2);
  auto &op3 = CurInst->getOperand(3);
  assert(op0.isReg() && op1.isReg() && op2.isReg() && op3.isReg());

  bool negateProduct = false, negateAddend = false;
  switch (opcode) {
  case AArch64::FMSUBSrrr:
  case AArch64::FMSUBDrrr: {
    negateProduct = true;
    break;
  }
  case AArch64::FNMADDSrrr:
  case AArch64::FNMADDDrrr: {
    negateAddend = true;
    negateProduct = true;
    break;
  }
  case AArch64::FNMSUBSrrr:
  case AArch64::FNMSUBDrrr: {
    negateAddend = true;
    break;
  }
  }

  auto a = readFromFPOperand(1);
  auto b = readFromFPOperand(2);
  auto c = readFromFPOperand(3);

  if (negateProduct) {
    a = createFNeg(a);
  }
  if (negateAddend) {
    c = createFNeg(c);
  }

  auto res = createFusedMultiplyAdd(a, b, c);

  updateOutputReg(res);
}

void arm2llvm::lift_fmla_mls(unsigned opcode) {
  auto &op1 = CurInst->getOperand(1);
  auto &op2 = CurInst->getOperand(2);
  auto &op3 = CurInst->getOperand(3);
  auto &op4 = CurInst->getOperand(4);
  assert(op1.isReg() && op2.isReg() && op3.isReg() && op4.isImm());

  bool negateProduct = false;
  switch (opcode) {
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

  if (negateProduct)
    a = createFNeg(a);
  auto res = createFusedMultiplyAdd(a, b, c);
  updateOutputReg(res);
}

void arm2llvm::lift_fmul_idx(unsigned opcode) {
  auto &op0 = CurInst->getOperand(0);
  auto &op1 = CurInst->getOperand(1);
  auto &op2 = CurInst->getOperand(2);
  auto &op3 = CurInst->getOperand(3);
  assert(op0.isReg() && op1.isReg() && op2.isReg() && op3.isImm());
  Instruction::BinaryOps op;
  switch (opcode) {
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
  auto res = createBinop(a, b, op);
  updateOutputReg(res);
}

void arm2llvm::lift_fpbinop(unsigned opcode) {
  Instruction::BinaryOps op;
  if (opcode == AArch64::FADDSrr || opcode == AArch64::FADDDrr) {
    op = Instruction::FAdd;
  } else if (opcode == AArch64::FMULSrr || opcode == AArch64::FMULDrr ||
             opcode == AArch64::FNMULSrr || opcode == AArch64::FNMULDrr) {
    op = Instruction::FMul;
  } else if (opcode == AArch64::FDIVSrr || opcode == AArch64::FDIVDrr) {
    op = Instruction::FDiv;
  } else if (opcode == AArch64::FSUBSrr || opcode == AArch64::FSUBDrr) {
    op = Instruction::FSub;
  } else {
    assert(false && "missed a case");
  }

  auto a = readFromFPOperand(1);
  auto b = readFromFPOperand(2);

  Value *res = createBinop(a, b, op);
  if (opcode == AArch64::FNMULSrr || opcode == AArch64::FNMULDrr) {
    res = createFNeg(res);
  }
  updateOutputReg(res);
}

// The exact semantics of the Arm pseudocode functions FPMin, FPMax, FPMinNum
// and FPMaxNum (shared/functions/float/fpmin etc. in the ISA XML), assuming
// FPCR.AH, FPCR.DN, and FPCR.FZ are all clear. a and b are scalars or vectors
// of float or double; vectors are handled lane-wise.
//
// We don't lift to llvm.minnum and friends: those leave the NaN result and the
// treatment of sNaN operands non-deterministic, which makes the lifted code
// less defined than the hardware. In particular, LLVM lowers llvm.minimumnum
// by first quieting each operand with FMINNM x, x, x; lifted as llvm.minnum,
// that is allowed to return its sNaN operand unchanged, causing false alarms.
Value *arm2llvm::createArmFPMinMax(Value *a, Value *b, bool isMin,
                                   bool isNum) {
  auto *ty = a->getType();
  auto &sem = ty->getScalarType()->getFltSemantics();
  unsigned eltBits = ty->getScalarSizeInBits();
  auto *intTy = ty->getWithNewType(Type::getIntNTy(Ctx, eltBits));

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
  auto *aSNaN = createIsFPClass(a, fcSNan);
  auto *bSNaN = createIsFPClass(b, fcSNan);
  auto *aNaN = createIsFPClass(a, fcNan);
  auto *nan =
      createSelect(aSNaN, a, createSelect(bSNaN, b, createSelect(aNaN, a, b)));
  unsigned quietBit = APFloat::semanticsPrecision(sem) - 2;
  auto *quietMask =
      ConstantInt::get(intTy, APInt::getOneBitSet(eltBits, quietBit));
  auto *quieted =
      createBitCast(createOr(createBitCast(nan, intTy), quietMask), ty);

  // otherwise, an ordinary comparison where -0.0 < +0.0; with no NaN operands,
  // llvm.minimum and llvm.maximum are exactly that
  auto *decl = Intrinsic::getOrInsertDeclaration(
      LiftedModule, isMin ? Intrinsic::minimum : Intrinsic::maximum, ty);
  Value *num = CallInst::Create(decl, {a, b}, nextName(), LLVMBB);

  auto *anyNaN = createFCmp(FCmpInst::FCMP_UNO, a, b);
  return createSelect(anyNaN, quieted, num);
}

void arm2llvm::lift_fminmax(unsigned opcode) {
  bool isMin, isNum;
  switch (opcode) {
  case AArch64::FMINSrr:
  case AArch64::FMINDrr:
  case AArch64::FMINv2f32:
  case AArch64::FMINv4f32:
  case AArch64::FMINv2f64:
    isMin = true;
    isNum = false;
    break;
  case AArch64::FMAXSrr:
  case AArch64::FMAXDrr:
  case AArch64::FMAXv2f32:
  case AArch64::FMAXv4f32:
  case AArch64::FMAXv2f64:
    isMin = false;
    isNum = false;
    break;
  case AArch64::FMINNMSrr:
  case AArch64::FMINNMDrr:
  case AArch64::FMINNMv2f32:
  case AArch64::FMINNMv4f32:
  case AArch64::FMINNMv2f64:
    isMin = true;
    isNum = true;
    break;
  case AArch64::FMAXNMSrr:
  case AArch64::FMAXNMDrr:
  case AArch64::FMAXNMv2f32:
  case AArch64::FMAXNMv4f32:
  case AArch64::FMAXNMv2f64:
    isMin = false;
    isNum = true;
    break;
  default:
    assert(false);
  }

  int eltSize = -1, numElts = -1;
  switch (opcode) {
  case AArch64::FMINv2f32:
  case AArch64::FMAXv2f32:
  case AArch64::FMINNMv2f32:
  case AArch64::FMAXNMv2f32:
    eltSize = 32;
    numElts = 2;
    break;
  case AArch64::FMINv4f32:
  case AArch64::FMAXv4f32:
  case AArch64::FMINNMv4f32:
  case AArch64::FMAXNMv4f32:
    eltSize = 32;
    numElts = 4;
    break;
  case AArch64::FMINv2f64:
  case AArch64::FMAXv2f64:
  case AArch64::FMINNMv2f64:
  case AArch64::FMAXNMv2f64:
    eltSize = 64;
    numElts = 2;
    break;
  default:
    break;
  }

  Value *a, *b;
  if (numElts == -1) {
    a = readFromFPOperand(1);
    b = readFromFPOperand(2);
  } else {
    a = readFromVecOperand(1, eltSize, numElts, /*isUpperHalf=*/false,
                           /*isFP=*/true);
    b = readFromVecOperand(2, eltSize, numElts, /*isUpperHalf=*/false,
                           /*isFP=*/true);
  }

  updateOutputReg(createArmFPMinMax(a, b, isMin, isNum));
}

// Pairwise and across-vector forms of FMIN, FMAX, FMINNM, and FMAXNM. These
// apply the same FPMin/FPMax/FPMinNum/FPMaxNum functions as the scalar
// instructions, so they use createArmFPMinMax too, and keep the operand order
// of the Arm pseudocode, which determines which NaN is returned.
void arm2llvm::lift_fminmax_pairwise(unsigned opcode) {
  bool isMin, isNum;
  switch (opcode) {
  case AArch64::FMINPv2f32:
  case AArch64::FMINPv4f32:
  case AArch64::FMINPv2f64:
  case AArch64::FMINPv2i32p:
  case AArch64::FMINPv2i64p:
  case AArch64::FMINVv4i32v:
    isMin = true;
    isNum = false;
    break;
  case AArch64::FMAXPv2f32:
  case AArch64::FMAXPv4f32:
  case AArch64::FMAXPv2f64:
  case AArch64::FMAXPv2i32p:
  case AArch64::FMAXPv2i64p:
  case AArch64::FMAXVv4i32v:
    isMin = false;
    isNum = false;
    break;
  case AArch64::FMINNMPv2f32:
  case AArch64::FMINNMPv4f32:
  case AArch64::FMINNMPv2f64:
  case AArch64::FMINNMPv2i32p:
  case AArch64::FMINNMPv2i64p:
  case AArch64::FMINNMVv4i32v:
    isMin = true;
    isNum = true;
    break;
  case AArch64::FMAXNMPv2f32:
  case AArch64::FMAXNMPv4f32:
  case AArch64::FMAXNMPv2f64:
  case AArch64::FMAXNMPv2i32p:
  case AArch64::FMAXNMPv2i64p:
  case AArch64::FMAXNMVv4i32v:
    isMin = false;
    isNum = true;
    break;
  default:
    assert(false);
  }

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

  switch (opcode) {
  // vector pairwise: concatenate Vm:Vn, then lane e of the result combines
  // lanes 2e and 2e+1 of the concatenation
  case AArch64::FMINPv2f32:
  case AArch64::FMINPv4f32:
  case AArch64::FMINPv2f64:
  case AArch64::FMAXPv2f32:
  case AArch64::FMAXPv4f32:
  case AArch64::FMAXPv2f64:
  case AArch64::FMINNMPv2f32:
  case AArch64::FMINNMPv4f32:
  case AArch64::FMINNMPv2f64:
  case AArch64::FMAXNMPv2f32:
  case AArch64::FMAXNMPv4f32:
  case AArch64::FMAXNMPv2f64: {
    unsigned eltSize, numElts;
    switch (opcode) {
    case AArch64::FMINPv2f32:
    case AArch64::FMAXPv2f32:
    case AArch64::FMINNMPv2f32:
    case AArch64::FMAXNMPv2f32:
      eltSize = 32;
      numElts = 2;
      break;
    case AArch64::FMINPv4f32:
    case AArch64::FMAXPv4f32:
    case AArch64::FMINNMPv4f32:
    case AArch64::FMAXNMPv4f32:
      eltSize = 32;
      numElts = 4;
      break;
    default:
      eltSize = 64;
      numElts = 2;
      break;
    }
    auto a = readFromVecOperand(1, eltSize, numElts, /*isUpperHalf=*/false,
                                /*isFP=*/true);
    auto b = readFromVecOperand(2, eltSize, numElts, /*isUpperHalf=*/false,
                                /*isFP=*/true);
    auto res = createArmFPMinMax(evens(a, b, 2 * numElts),
                                 odds(a, b, 2 * numElts), isMin, isNum);
    updateOutputReg(res);
    break;
  }

  // scalar pairwise: combine the two lanes of the source
  case AArch64::FMINPv2i32p:
  case AArch64::FMAXPv2i32p:
  case AArch64::FMINNMPv2i32p:
  case AArch64::FMAXNMPv2i32p:
  case AArch64::FMINPv2i64p:
  case AArch64::FMAXPv2i64p:
  case AArch64::FMINNMPv2i64p:
  case AArch64::FMAXNMPv2i64p: {
    bool is32 = opcode == AArch64::FMINPv2i32p ||
                opcode == AArch64::FMAXPv2i32p ||
                opcode == AArch64::FMINNMPv2i32p ||
                opcode == AArch64::FMAXNMPv2i32p;
    auto v = readFromVecOperand(1, is32 ? 32 : 64, 2, /*isUpperHalf=*/false,
                                /*isFP=*/true);
    auto res = createArmFPMinMax(createExtractElement(v, 0),
                                 createExtractElement(v, 1), isMin, isNum);
    updateOutputReg(res);
    break;
  }

  // across vector: FPReduce splits the vector into halves, reduces each, and
  // combines them as op(lo, hi); for a power-of-two number of lanes, that is
  // the same as repeatedly combining adjacent lanes, lower lane first
  case AArch64::FMINVv4i32v:
  case AArch64::FMAXVv4i32v:
  case AArch64::FMINNMVv4i32v:
  case AArch64::FMAXNMVv4i32v: {
    unsigned numElts = 4;
    Value *v = readFromVecOperand(1, 32, numElts, /*isUpperHalf=*/false,
                                  /*isFP=*/true);
    for (; numElts > 1; numElts /= 2)
      v = createArmFPMinMax(evens(v, nullptr, numElts),
                            odds(v, nullptr, numElts), isMin, isNum);
    updateOutputReg(createExtractElement(v, 0));
    break;
  }

  default:
    assert(false);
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
  int w = (opcode == AArch64::FMOVSi) ? 32 : 64;
  auto floatVal = getUnsignedIntConst(VFPExpandImm(imm, w), 64);
  updateOutputReg(floatVal);
}

void arm2llvm::lift_fmov_1() {
  auto v = readFromOperand(1);
  updateOutputReg(v);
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

void arm2llvm::lift_cvtf_1(unsigned opcode) {
  auto &op0 = CurInst->getOperand(0);
  auto &op1 = CurInst->getOperand(1);
  assert(op0.isReg() && op1.isReg());

  auto isSigned =
      opcode == AArch64::SCVTFUWSri || opcode == AArch64::SCVTFUWDri ||
      opcode == AArch64::SCVTFUXSri || opcode == AArch64::SCVTFUXDri;

  auto fTy = getFPType(getRegSize(op0.getReg()));
  auto val = readFromOperand(1);
  auto converted = isSigned ? createSIToFP(val, fTy) : createUIToFP(val, fTy);

  updateOutputReg(converted);
}

void arm2llvm::lift_frint(unsigned opcode) {
  auto &op1 = CurInst->getOperand(1);
  assert(op1.isReg());
  auto *v = readFromFPOperand(1);
  auto md = MDString::get(Ctx, "fpexcept.strict");
  Value *converted{nullptr};
  switch (opcode) {
  case AArch64::FRINTXSr:
  case AArch64::FRINTXDr: {
    converted = createRound(v);
    break;
  }
  case AArch64::FRINTASr:
  case AArch64::FRINTADr: {
    converted = createConstrainedRound(v, md);
    break;
  }
  case AArch64::FRINTMSr:
  case AArch64::FRINTMDr: {
    converted = createConstrainedFloor(v, md);
    break;
  }
  case AArch64::FRINTPSr:
  case AArch64::FRINTPDr: {
    converted = createConstrainedCeil(v, md);
    break;
  }
  case AArch64::FRINTZSr:
  case AArch64::FRINTZDr:
  case AArch64::FRINTNSr:
  case AArch64::FRINTNDr:
  case AArch64::FRINTISr:
  case AArch64::FRINTIDr: {
    // FRINTI uses the FPCR rounding mode, which we assume is RNE (the
    // default) and doesn't raise inexact, so it is nearbyint
    Intrinsic::ID IID;
    if (opcode == AArch64::FRINTZSr || opcode == AArch64::FRINTZDr)
      IID = Intrinsic::trunc;
    else if (opcode == AArch64::FRINTNSr || opcode == AArch64::FRINTNDr)
      IID = Intrinsic::roundeven;
    else
      IID = Intrinsic::nearbyint;
    auto *decl =
        Intrinsic::getOrInsertDeclaration(LiftedModule, IID, v->getType());
    converted = CallInst::Create(decl, {v}, nextName(), LLVMBB);
    break;
  }
  default:
    assert(false);
  }
  updateOutputReg(converted);
}

void arm2llvm::lift_fcvt_4() {
  auto &op0 = CurInst->getOperand(0);
  auto &op1 = CurInst->getOperand(1);
  assert(op0.isReg() && op1.isReg());

  auto op0Size = getRegSize(op0.getReg());
  auto op1Size = getRegSize(op1.getReg());

  auto fTy = getFPType(op0Size);
  auto fp_val = readFromFPOperand(1);

  auto converted =
      op0Size < op1Size ? createFPTrunc(fp_val, fTy) : createFPExt(fp_val, fTy);

  updateOutputReg(converted);
}

void arm2llvm::lift_fcvt_3() {
  // TODO
  *out << "\nERROR: only float and double supported (not bfloat, half, "
          "fp128, etc.)\n\n";
  exit(-1);
}

void arm2llvm::lift_fcvt_1(unsigned opcode) {
  auto &op0 = CurInst->getOperand(0);
  auto &op1 = CurInst->getOperand(1);
  assert(op0.isReg() && op1.isReg());

  auto isSigned =
      opcode == AArch64::FCVTZSUWHr || opcode == AArch64::FCVTZSUWSr ||
      opcode == AArch64::FCVTZSUWDr || opcode == AArch64::FCVTZSUXHr ||
      opcode == AArch64::FCVTZSUXSr || opcode == AArch64::FCVTZSUXDr;

  auto op0Size = getRegSize(op0.getReg());

  auto fp_val = readFromFPOperand(1);
  auto converted = isSigned ? createFPToSI_sat(fp_val, getIntTy(op0Size))
                            : createFPToUI_sat(fp_val, getIntTy(op0Size));
  updateOutputReg(converted);
}

void arm2llvm::lift_fneg() {
  auto fVal = readFromFPOperand(1);
  auto res = createFNeg(fVal);
  updateOutputReg(res);
}
