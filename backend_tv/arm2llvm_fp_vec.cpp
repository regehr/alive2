#include "llvm/ADT/StringSwitch.h"
#include "backend_tv/arm2llvm.h"

#include "Target/AArch64/MCTargetDesc/AArch64MCAsmInfo.h"

using namespace lifter;
using namespace llvm;

// FCMEQ, FCMGE, FCMGT, and, against zero only, FCMLE and FCMLT; and FACGE
// and FACGT, which compare FPAbs of both operands. each lane becomes all
// ones or all zeros; a NaN compares false. the "rz" forms compare with
// zero. the scalar forms (FCMEQ32, FACGT16, FCMLEv1i64rz) write one lane,
// the width of their registers
void arm2llvm::lift_fcm(unsigned opcode) {
  StringRef name = MCII->getName(opcode);
  StringRef mnemonic;
  unsigned eltSize, numElts;
  StringRef suffix = name.drop_front(5);
  bool scalar = suffix.starts_with("v1i") ||
                llvm::all_of(suffix, [](char c) { return isDigit(c); });
  if (scalar) {
    mnemonic = name.take_front(5);
    eltSize = getRegSize(CurInst->getOperand(0).getReg());
    numElts = 1;
  } else {
    auto split = splitVecFPName(opcode);
    mnemonic = split.mnemonic;
    eltSize = split.eltSize;
    numElts = split.numElts;
  }
  bool isAbs = mnemonic.starts_with("FAC");
  auto pred = StringSwitch<FCmpInst::Predicate>(mnemonic)
                  .Case("FCMEQ", FCmpInst::FCMP_OEQ)
                  .Case("FCMGE", FCmpInst::FCMP_OGE)
                  .Case("FCMGT", FCmpInst::FCMP_OGT)
                  .Case("FCMLE", FCmpInst::FCMP_OLE)
                  .Case("FCMLT", FCmpInst::FCMP_OLT)
                  .Case("FACGE", FCmpInst::FCMP_OGE)
                  .Case("FACGT", FCmpInst::FCMP_OGT)
                  .Default(FCmpInst::BAD_FCMP_PREDICATE);
  assert(pred != FCmpInst::BAD_FCMP_PREDICATE);
  Type *ty = scalar ? getFPType(eltSize) : getVecTy(eltSize, numElts, true);
  Type *intTy = scalar ? getIntTy(eltSize) : getVecTy(eltSize, numElts);
  Value *a = readFromRegTyped(CurInst->getOperand(1).getReg(), ty);
  Value *b = name.ends_with("rz")
                 ? Constant::getNullValue(ty)
                 : readFromRegTyped(CurInst->getOperand(2).getReg(), ty);
  if (isAbs) {
    a = createFAbs(a);
    b = createFAbs(b);
  }
  updateOutputReg(createSExt(createFCmp(pred, a, b), intTy));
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


arm2llvm::VecFPName arm2llvm::splitVecFPName(unsigned opcode) const {
  StringRef name = MCII->getName(opcode);
  // the arrangement starts at the last 'v' that a digit follows
  size_t pos = StringRef::npos;
  for (size_t i = 0; i + 1 < name.size(); ++i)
    if (name[i] == 'v' && isDigit(name[i + 1]))
      pos = i;
  assert(pos != StringRef::npos);
  StringRef rest = name.substr(pos + 1);
  unsigned numElts, eltSize;
  bool bad = rest.consumeInteger(10, numElts);
  assert(!bad && (rest.front() == 'f' || rest.front() == 'i'));
  rest = rest.drop_front();
  bad |= rest.consumeInteger(10, eltSize);
  // the scalar pairwise forms, such as FADDPv2i16p, read two lanes, which
  // can be 32 bits in all
  assert(!bad && (numElts * eltSize == 64 || numElts * eltSize == 128 ||
                  (rest == "p" && numElts == 2)));
  (void)bad;
  return {name.take_front(pos), eltSize, numElts};
}

// vector FP arithmetic, lane by lane, with the NaN results of the Arm
// pseudocode (FPCR.DN and FPCR.AH clear), as for the scalar instructions
void arm2llvm::lift_vec_fp(unsigned opcode) {
  auto [mnemonic, eltSize, numElts] = splitVecFPName(opcode);
  bool indexed = MCII->getName(opcode).ends_with("_indexed");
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
  if (mnemonic == "FABS") {
    res = createFAbs(vec(1));
  } else if (mnemonic == "FNEG") {
    res = createFNeg(vec(1));
  } else if (mnemonic == "FSQRT") {
    res = armSqrt(vec(1));
  } else if (mnemonic.starts_with("FRINT")) {
    assert(mnemonic.size() == 6);
    res = armRoundInt(vec(1), mnemonic.back());
  } else if (mnemonic == "FADD") {
    res = binop(vec(1), vec(2), Instruction::FAdd);
  } else if (mnemonic == "FSUB") {
    res = binop(vec(1), vec(2), Instruction::FSub);
  } else if (mnemonic == "FMUL") {
    res = binop(vec(1), indexed ? element(2, 3) : vec(2), Instruction::FMul);
  } else if (mnemonic == "FDIV") {
    res = binop(vec(1), vec(2), Instruction::FDiv);
  } else if (mnemonic == "FABD") {
    // FPAbs(FPSub(a, b)), which clears the sign of a NaN too
    res = createFAbs(binop(vec(1), vec(2), Instruction::FSub));
  } else if (mnemonic == "FADDP" && MCII->getName(opcode).ends_with("p")) {
    // scalar pairwise: the sum of the source's two lanes
    auto v = vec(1);
    res = binop(createExtractElement(v, 0), createExtractElement(v, 1),
                Instruction::FAdd);
  } else if (mnemonic == "FADDP") {
    // lane e adds lanes 2e and 2e+1 of the concatenation Vm:Vn
    SmallVector<int, 16> evens, odds;
    for (unsigned i = 0; i < 2 * numElts; i += 2) {
      evens.push_back(i);
      odds.push_back(i + 1);
    }
    auto a = vec(1), b = vec(2);
    res = binop(createShuffleVector(a, b, evens),
                createShuffleVector(a, b, odds), Instruction::FAdd);
  } else if (mnemonic == "FMLA" || mnemonic == "FMLS") {
    // FPMulAdd(Vd, Vn, Vm), with FPNeg applied to Vn's lane for FMLS;
    // operand 1 is the old Vd
    auto a = vec(2);
    if (mnemonic == "FMLS")
      a = createFNeg(a);
    res = armMulAdd(vec(1), a, indexed ? element(3, 4) : vec(3));
  } else {
    *out << "\nERROR: unexpected vector FP opcode " << mnemonic.str()
         << "\n\n";
    exit(-1);
  }
  updateOutputReg(res);
}
