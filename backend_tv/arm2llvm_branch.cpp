#include "backend_tv/arm2llvm.h"

#include "Target/AArch64/MCTargetDesc/AArch64MCAsmInfo.h"

using namespace std;
using namespace lifter;
using namespace llvm;

void arm2llvm::lift_tbz(unsigned opcode) {
  auto i1 = getIntTy(1);
  auto size = getOperandRegSize(0);
  auto operand = readFromOperand(0);
  assert(operand != nullptr && "operand is null");
  auto bit_pos = getImm(1);
  auto shift = createMaskedLShr(operand, getUnsignedIntConst(bit_pos, size));
  auto bit_set = createTrunc(shift, i1);

  auto [taken, not_taken] = getBranchTargetsOperand(2);
  if (opcode == AArch64::TBNZW || opcode == AArch64::TBNZX)
    createBranch(bit_set, taken, not_taken);
  else
    createBranch(bit_set, not_taken, taken);
}

void arm2llvm::lift_cbnz() {
  auto operand = readFromOperand(0);
  assert(operand != nullptr && "operand is null");
  auto cond_val = createICmp(ICmpInst::Predicate::ICMP_NE, operand,
                             getUnsignedIntConst(0, getBitWidth(operand)));
  auto [taken, not_taken] = getBranchTargetsOperand(1);
  createBranch(cond_val, taken, not_taken);
}

void arm2llvm::lift_cbz() {
  auto operand = readFromOperand(0);
  assert(operand != nullptr && "operand is null");
  auto cond_val = createICmp(ICmpInst::Predicate::ICMP_EQ, operand,
                             getUnsignedIntConst(0, getBitWidth(operand)));
  auto [taken, not_taken] = getBranchTargetsOperand(1);
  createBranch(cond_val, taken, not_taken);
}

void arm2llvm::lift_branch() {
  BasicBlock *dst{nullptr};
  // JDR: I don't understand this
  if (CurInst->getOperand(0).isImm()) {
    // handles the case when we add an entry block with no predecessors
    auto &dst_name = Str->MF.BBs[getImm(0)].getName();
    dst = getBBByName(dst_name);
  } else {
    dst = getBB(CurInst->getOperand(0));
  }
  if (dst) {
    createBranch(dst);
  } else if (inlineAsmMode) {
    asmError("a jump to a label outside the asm block is not supported");
  } else {
    // ok, if we don't have a destination block then we left this
    // dangling on purpose, with the assumption that it's a tail
    // call
    doDirectCall();
    doReturn();
  }
}

void arm2llvm::lift_bcc() {
  auto cond_val = conditionHolds(getImm(0));
  auto [taken, not_taken] = getBranchTargetsOperand(1);
  createBranch(cond_val, taken, not_taken);
}
