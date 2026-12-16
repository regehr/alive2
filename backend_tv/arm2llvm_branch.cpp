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
  auto *dst = getBB(CurInst->getOperand(0));
  if (dst) {
    createBranch(dst);
  } else {
    // liftInlineAsm() has already rejected branches that leave the block
    assert(!inlineAsmMode && "inline asm branch to a label outside the block");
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

/*
 * jump tables; see mc2llvm::findDispatches(). llc dispatches through a
 * jump table like this, where the entries are (target - .LBB0_2) >> 2:
 *
 *   adrp x9, .LJTI0_0
 *   add  x9, x9, :lo12:.LJTI0_0
 *   adr  x10, .LBB0_2
 *   ldrb w11, [x9, x8]
 *   add  x10, x10, x11, lsl #2
 *   br   x10
 *
 * with ldrh for 16-bit entries, and at -O0, ldrsw of 32-bit entries that
 * are relative to an adr's own label
 */
unsigned arm2llvm::jtReg(unsigned Reg) {
  if (Reg == AArch64::W29)
    return AArch64::FP;
  if (Reg == AArch64::W30)
    return AArch64::LR;
  if (Reg >= AArch64::W0 && Reg <= AArch64::W28)
    return Reg - AArch64::W0 + AArch64::X0;
  return Reg;
}

optional<unsigned> arm2llvm::jtBranchReg(const MCInst &I) {
  if (I.getOpcode() == AArch64::BR)
    return I.getOperand(0).getReg();
  return nullopt;
}

optional<pair<unsigned, mc2llvm::JTVal>>
arm2llvm::jtTransfer(const MCInst &I, const JTState &S) {
  auto reg = [&](unsigned idx) -> const JTVal * {
    auto &op = I.getOperand(idx);
    return op.isReg() ? jtLookup(S, op.getReg()) : nullptr;
  };
  auto isBase = [](const JTVal *v) {
    return v && (v->kind == JTVal::Base || v->kind == JTVal::BasePlus);
  };
  auto dst = [&]() { return I.getOperand(0).getReg(); };

  switch (I.getOpcode()) {
  case AArch64::ADR:
    if (auto sym = operandSymbol(I.getOperand(1)))
      return pair{dst(), JTVal{isCodeLabel(*sym) ? JTVal::CodeAddr
                                                 : JTVal::Base,
                               *sym}};
    return nullopt;

  case AArch64::ADDXri:
    // add x9, x9, :lo12:.LJTI0_0 completes the address that adrp began
    if (auto sym = operandSymbol(I.getOperand(2)))
      return pair{dst(), JTVal{JTVal::Base, *sym}};
    if (auto *v = reg(1); v && I.getOperand(2).getImm() == 0)
      return pair{dst(), *v};
    if (auto *v = reg(1); isBase(v))
      return pair{dst(), JTVal{JTVal::BasePlus, v->sym}};
    return nullopt;

  case AArch64::ADDXrs:
  case AArch64::ADDXrx:
  case AArch64::ADDXrx64: {
    auto *a = reg(1), *b = reg(2);
    if (b && b->kind == JTVal::CodeAddr)
      std::swap(a, b);
    if (a && a->kind == JTVal::CodeAddr && b && b->kind == JTVal::Entry)
      return pair{dst(), JTVal{JTVal::Target, b->sym}};
    if (isBase(a))
      return pair{dst(), JTVal{JTVal::BasePlus, a->sym}};
    if (isBase(b))
      return pair{dst(), JTVal{JTVal::BasePlus, b->sym}};
    return nullopt;
  }

  case AArch64::ORRXrs:
    // mov x9, x8
    if (I.getOperand(1).getReg() == AArch64::XZR &&
        I.getOperand(3).getImm() == 0)
      if (auto *v = reg(2))
        return pair{dst(), *v};
    return nullopt;

  case AArch64::LDRBBroX:
  case AArch64::LDRBBroW:
  case AArch64::LDRBBui:
  case AArch64::LDRSBWroX:
  case AArch64::LDRSBWroW:
  case AArch64::LDRSBWui:
  case AArch64::LDRSBXroX:
  case AArch64::LDRSBXroW:
  case AArch64::LDRSBXui:
  case AArch64::LDRHHroX:
  case AArch64::LDRHHroW:
  case AArch64::LDRHHui:
  case AArch64::LDRSHWroX:
  case AArch64::LDRSHWroW:
  case AArch64::LDRSHWui:
  case AArch64::LDRSHXroX:
  case AArch64::LDRSHXroW:
  case AArch64::LDRSHXui:
  case AArch64::LDRWroX:
  case AArch64::LDRWroW:
  case AArch64::LDRWui:
  case AArch64::LDRSWroX:
  case AArch64::LDRSWroW:
  case AArch64::LDRSWui:
  case AArch64::LDRXroX:
  case AArch64::LDRXroW:
  case AArch64::LDRXui:
    if (auto *v = reg(1); isBase(v))
      return pair{dst(), JTVal{JTVal::Entry, v->sym}};
    return nullopt;

  default:
    return nullopt;
  }
}
