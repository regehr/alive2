#include "backend_tv/arm2llvm.h"

#include "Target/AArch64/MCTargetDesc/AArch64MCAsmInfo.h"

using namespace lifter;
using namespace llvm;

void arm2llvm::lift_csinc() {
  auto size = getOperandRegSize(0);
  assert(CurInst->getOperand(1).isReg() && CurInst->getOperand(2).isReg());
  assert(CurInst->getOperand(3).isImm());

  auto a = readFromOperand(1);
  auto b = readFromOperand(2);

  auto cond_val_imm = getImm(3);
  auto cond_val = conditionHolds(cond_val_imm);

  auto inc = createAdd(b, getUnsignedIntConst(1, size));
  auto sel = createSelect(cond_val, a, inc);

  updateOutputReg(sel);
}

void arm2llvm::lift_csinv_csneg(unsigned opcode) {
  auto size = getOperandRegSize(0);
  // csinv dst, a, b, cond: if (cond) a else ~b
  // csneg dst, a, b, cond: if (cond) a else -b
  assert(CurInst->getNumOperands() == 4); // dst, lhs, rhs, cond
  assert(CurInst->getOperand(1).isReg() && CurInst->getOperand(2).isReg());
  assert(CurInst->getOperand(3).isImm());

  auto a = readFromOperand(1);
  auto b = readFromOperand(2);
  auto cond_val_imm = getImm(3);
  auto cond_val = conditionHolds(cond_val_imm);

  auto inverted_b = createNot(b);

  if (opcode == AArch64::CSNEGWr || opcode == AArch64::CSNEGXr) {
    auto negated_b = createAdd(inverted_b, getUnsignedIntConst(1, size));
    auto ret = createSelect(cond_val, a, negated_b);
    updateOutputReg(ret);
  } else {
    auto ret = createSelect(cond_val, a, inverted_b);
    updateOutputReg(ret);
  }
}

// ccmn a, b, #nzcv, cond
// if (cond) NZCV = flags of AddWithCarry(a, b, 0) else NZCV = #nzcv
void arm2llvm::lift_ccmn() {
  assert(CurInst->getNumOperands() == 4); // lhs, rhs, nzcv, cond

  auto a = readFromOperand(0);
  auto b = readFromOperand(1, getOperandRegSize(0));
  auto [imm_n, imm_z, imm_c, imm_v] = splitImmNZCV(getImm(2));
  auto cond = conditionHolds(getImm(3));

  auto [res, flags] = addWithCarry(a, b, getBoolConst(false));
  auto [n, z, c, v] = flags;

  setN(createSelect(cond, n, imm_n));
  setZ(createSelect(cond, z, imm_z));
  setC(createSelect(cond, c, imm_c));
  setV(createSelect(cond, v, imm_v));
}

// ccmp a, b, #nzcv, cond
// if (cond) NZCV = flags of AddWithCarry(a, NOT(b), 1) else NZCV = #nzcv
void arm2llvm::lift_ccmp() {
  assert(CurInst->getNumOperands() == 4); // lhs, rhs, nzcv, cond

  auto a = readFromOperand(0);
  auto b = readFromOperand(1, getOperandRegSize(0));
  auto [imm_n, imm_z, imm_c, imm_v] = splitImmNZCV(getImm(2));
  auto cond = conditionHolds(getImm(3));

  auto [res, flags] = addWithCarry(a, createNot(b), getBoolConst(true));
  auto [n, z, c, v] = flags;

  setN(createSelect(cond, n, imm_n));
  setZ(createSelect(cond, z, imm_z));
  setC(createSelect(cond, c, imm_c));
  setV(createSelect(cond, v, imm_v));
}

void arm2llvm::lift_csel() {
  assert(CurInst->getNumOperands() == 4); // dst, lhs, rhs, cond
  assert(CurInst->getOperand(1).isReg() && CurInst->getOperand(2).isReg());
  assert(CurInst->getOperand(3).isImm());

  auto a = readFromOperand(1);
  auto b = readFromOperand(2);
  auto cond_val_imm = getImm(3);
  auto cond_val = conditionHolds(cond_val_imm);

  auto result = createSelect(cond_val, a, b);
  updateOutputReg(result);
}
