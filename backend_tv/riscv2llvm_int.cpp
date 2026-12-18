/*
 * lifting for the scalar integer instructions: the base ISA, Zicond, M,
 * and B (Zba, Zbb, Zbs). riscv2llvm::lift() in riscv2llvm_insns.cpp
 * dispatches to these
 */

#include "backend_tv/riscv2llvm.h"

#include "Target/RISCV/MCTargetDesc/RISCVMCAsmInfo.h"

#include "llvm/BinaryFormat/ELF.h"

#define GET_INSTRINFO_ENUM
#include "Target/RISCV/RISCVGenInstrInfo.inc"

#define GET_REGINFO_ENUM
#include "Target/RISCV/RISCVGenRegisterInfo.inc"

using namespace std;
using namespace lifter;
using namespace llvm;

/*
 * control flow
 */

// JAL is a direct jump when its link address is discarded. C_J is also
// what checkEntryBlock uses for the branch out of the synthetic entry
// block.
void riscv2llvm::liftJump(unsigned opcode) {
  /*
   * copied from ARM -- maybe move to portable code
   */
  int operand = 0;
  if (opcode == RISCV::JAL) {
    if (CurInst->getOperand(0).getReg() != RISCV::X0) {
      *out << "\nERROR: JAL with a nonzero destination register is not "
              "supported\n";
      exit(-1);
    }
    operand = 1;
  }
  auto *dst = getBB(CurInst->getOperand(operand));
  if (dst) {
    createBranch(dst);
  } else {
    // liftInlineAsm() has already rejected branches that leave the block
    assert(!inlineAsmMode && "inline asm branch to a label outside the block");
    // ok, if we don't have a destination block then we left this
    // dangling on purpose, with the assumption that it's a tail
    // call
    auto returnAddress = readFromReg(RISCV::X1, getIntTy(64));
    doDirectCall(operand);
    doReturn(returnAddress);
  }
}

void riscv2llvm::liftTail() {
  // A tail jump passes the current ra to the callee. Capture it before the
  // abstract call invalidates caller-saved registers, including ra.
  auto returnAddress = readFromReg(RISCV::X1, getIntTy(64));
  doDirectCall();
  doReturn(returnAddress);
}

void riscv2llvm::liftJALR() {
  // JALR is a return, an indirect call, or an indirect tail call, told
  // apart by which register receives the link address and which one holds
  // the target.
  auto linkReg = CurInst->getOperand(0).getReg();
  auto targetReg = CurInst->getOperand(1).getReg();

  if (auto it = dispatches.find(CurInst); it != dispatches.end()) {
    // jr rs -- through a jump table
    auto target = createAdd(readFromRegOperand(1),
                            getSignedIntConst(getImm(2), 64));
    liftDispatch(target, it->second);
    return;
  }

  if (linkReg == RISCV::X0 && targetReg == RISCV::X1) {
    // jalr zero, ra, 0 -- the canonical return
    if (CurInst->getOperand(2).getImm() != 0) {
      *out << "\nERROR: return through JALR with a nonzero offset is not "
              "supported\n";
      exit(-1);
    }
    doReturn();
  } else if (linkReg == RISCV::X1) {
    // jalr ra, rs, 0 -- an indirect call
    doIndirectCall();
  } else if (linkReg == RISCV::X0) {
    // jr rs -- an indirect tail call. The callee inherits our return
    // address, so read ra before the abstract call invalidates it.
    auto returnAddress = readFromReg(RISCV::X1, getIntTy(64));
    doIndirectCall();
    doReturn(returnAddress);
  } else {
    *out << "\nERROR: JALR with an unsupported link register is not "
            "supported\n";
    exit(-1);
  }
}

void riscv2llvm::liftBranch(CmpInst::Predicate pred) {
  auto a = readFromRegOperand(0);
  auto b = readFromRegOperand(1);
  auto [dst_true, dst_false] = getBranchTargetsOperand(2);
  auto cond = createICmp(pred, a, b);
  createBranch(cond, dst_true, dst_false);
}

/*
 * loads and stores
 */

void riscv2llvm::liftLoad(unsigned bits, bool sExt) {
  auto i64ty = getIntTy(64);
  auto ty = getIntTy(bits);
  Value *loaded = createLoad(ty, getPointerOperand());
  if (ty != i64ty)
    loaded = sExt ? createSExt(loaded, i64ty) : createZExt(loaded, i64ty);
  updateOutputReg(loaded);
}

void riscv2llvm::liftStore(unsigned bits) {
  // the low bits of the source register
  auto value = readFromRegOperand(0, getIntTy(bits));
  createStore(value, getPointerOperand());
}

/*
 * Zcmp: compressed prologues and epilogues. The ISA manual gives these as
 * pseudocode, not Sail
 */

// the registers that rlist names (4 = {ra}, 5 = {ra, s0}, ..., 14 =
// {ra, s0-s9}, 15 = {ra, s0-s11}), in the order the pseudocode stores and
// loads them: x27 down to x18, then x9, x8, x1. and stack_adj_base, the
// RV64 frame size that holds them
static void zcmpRegs(int64_t rlist, SmallVectorImpl<unsigned> &regs,
                     unsigned &base) {
  assert(rlist >= 4 && rlist <= 15 && "reserved rlist");
  // number of registers from x18 up: s2-s9 for rlist 7-14, s2-s11 for 15
  unsigned nHigh = rlist == 15 ? 10 : rlist >= 7 ? rlist - 6 : 0;
  for (unsigned i = nHigh; i > 0; --i)
    regs.push_back(RISCV::X18 + i - 1);
  if (rlist >= 6)
    regs.push_back(RISCV::X9);
  if (rlist >= 5)
    regs.push_back(RISCV::X8);
  regs.push_back(RISCV::X1);
  static const unsigned bases[16] = {0,  0,  0,  0,  16, 16, 32, 32,
                                     48, 48, 64, 64, 80, 80, 96, 112};
  base = bases[rlist];
}

// CM_PUSH: store the listed registers at sp-8, sp-16, ... (x27 first,
// ra last), then sp -= stack_adj, where stack_adj = stack_adj_base +
// spimm * 16. the MCInst holds rlist and spimm * 16
//
// CM_POP, CM_POPRET, CM_POPRETZ: load the same slots of the frame being
// destroyed, from sp + stack_adj - 8 down, then sp += stack_adj;
// cm.popretz also zeroes a0, and both popret forms then return
void riscv2llvm::liftZcmpPushPop(unsigned opcode) {
  SmallVector<unsigned, 13> regs;
  unsigned base;
  auto rlist = getImm(0);
  if (rlist < 4) {
    *out << "\nERROR: reserved Zcmp register list\n\n";
    exit(-1);
  }
  zcmpRegs(rlist, regs, base);
  int64_t stackAdj = base + getImm(1);
  auto i64 = getIntTy(64);
  auto ptrTy = PointerType::get(Ctx, 0);
  auto sp = readFromReg(RISCV::X2, ptrTy);
  bool push = opcode == RISCV::CM_PUSH;
  // the first slot, relative to sp on entry
  int64_t off = push ? -8 : stackAdj - 8;
  for (auto reg : regs) {
    auto addr = createGEP(getIntTy(8), sp, {getSignedIntConst(off, 64)},
                          nextName());
    if (push)
      createStore(readFromReg(reg, i64), addr);
    else
      updateReg(createLoad(i64, addr), reg);
    off -= 8;
  }
  auto spInt = readFromReg(RISCV::X2, i64);
  updateReg(createAdd(spInt, getSignedIntConst(push ? -stackAdj : stackAdj,
                                               64)),
            RISCV::X2);
  if (opcode == RISCV::CM_POPRETZ)
    updateReg(getUnsignedIntConst(0, 64), RISCV::X10);
  if (opcode == RISCV::CM_POPRET || opcode == RISCV::CM_POPRETZ)
    doReturn();
}

// CM_MVSA01 r1s', r2s': r1s' = a0, r2s' = a1
// CM_MVA01S r1s', r2s': a0 = r1s', a1 = r2s'
// the sources are read before either destination is written; the
// assembler only accepts s0-s7, and two different registers for mvsa01
void riscv2llvm::liftZcmpMove(unsigned opcode) {
  auto i64 = getIntTy(64);
  auto r1 = CurInst->getOperand(0).getReg();
  auto r2 = CurInst->getOperand(1).getReg();
  if (opcode == RISCV::CM_MVSA01) {
    auto a0 = readFromReg(RISCV::X10, i64), a1 = readFromReg(RISCV::X11, i64);
    updateReg(a0, r1);
    updateReg(a1, r2);
  } else {
    auto v1 = readFromReg(r1, i64), v2 = readFromReg(r2, i64);
    updateReg(v1, RISCV::X10);
    updateReg(v2, RISCV::X11);
  }
}

/*
 * base integer arithmetic
 */

void riscv2llvm::liftLUI() {
  auto op1 = CurInst->getOperand(1);
  if (op1.isImm()) {
    auto imm = readFromImmOperand(1, 20, 64);
    auto amt = getUnsignedIntConst(12, 64);
    auto immShifted = createRawShl(imm, amt);
    updateOutputReg(immShifted);
  } else {
    // the assembler gives lui only an immediate or an expression
    assert(op1.isExpr());
    auto expr = op1.getExpr();
    auto rvExpr = dyn_cast<MCSpecifierExpr>(expr);
    assert(rvExpr);
    auto specifier = rvExpr->getSpecifier();
    switch (specifier) {
    case ELF::R_RISCV_HI20:
      // rather than the symbol's real high bits, an arbitrary value, which
      // %lo consumers (ADDI, loads, stores) check that their base register
      // holds; see hiTagName() and getPointerFromMCExpr(). any other use of
      // rd sees a value unrelated to the address, and so fails to verify
      updateOutputReg(getHiTag(hiTagName(decodeSymbolOperand(expr))));
      break;
    default: {
      // MCAsmInfo::getSpecifierName() only knows @ specifiers, so print
      // the whole operand, which names a % specifier such as %tprel_hi
      string s;
      raw_string_ostream os(s);
      MAI->printExpr(os, *expr);
      *out << "\nERROR: lui with " << s << " is not supported\n\n";
      exit(-1);
    }
    }
  }
}

// auipc rd, %pcrel_hi(sym) is the first half of a pc-relative address,
// as in the expansion of lla: the second half, an addi, load, or store,
// says %pcrel_lo(label), where label marks the auipc. like lui, it writes
// a tag (see getHiTag()), here one per label, which the %pcrel_lo user
// checks before using the symbol's address
void riscv2llvm::liftAUIPC() {
  auto op1 = CurInst->getOperand(1);
  auto unsupported = [&](const char *what) {
    *out << "\nERROR: auipc " << what << " is not supported\n\n";
    exit(-1);
  };
  if (!op1.isExpr())
    unsupported("with an immediate operand");
  auto sym = decodeSymbolOperand(op1.getExpr());
  if (sym.specifier != RISCV::S_PCREL_HI)
    unsupported("without %pcrel_hi");
  // the label that %pcrel_lo names is the one that starts this block
  auto &instrs = MCBB->getInstrs();
  if (CurInst != &instrs.front() || MCBB->getName().empty())
    unsupported("without a label of its own");
  auto &label = MCBB->getName();
  pcrelHi[label] = op1.getExpr();
  updateOutputReg(getHiTag("%pcrel_hi " + label));
}

// c.add rd, rs2 is (rd, rd, rs2), the same layout as add. with rd = x0
// it is a HINT (e.g. c.ntl.all), and updateReg() drops the write
void riscv2llvm::liftIntBinary(unsigned opcode) {
  auto a = readFromRegOperand(1);
  auto b = readFromRegOperand(2);
  Value *res{nullptr};
  switch (opcode) {
  case RISCV::C_ADD:
  case RISCV::ADD:
    res = createAdd(a, b);
    break;
  case RISCV::SUB:
    res = createSub(a, b);
    break;
  case RISCV::OR:
    res = createOr(a, b);
    break;
  case RISCV::AND:
    res = createAnd(a, b);
    break;
  case RISCV::XOR:
    res = createXor(a, b);
    break;
  case RISCV::SRL:
    res = createMaskedLShr(a, b);
    break;
  case RISCV::SRA:
    res = createMaskedAShr(a, b);
    break;
  case RISCV::SLL:
    res = createMaskedShl(a, b);
    break;
  default:
    assert(false);
  }
  updateOutputReg(res);
}

void riscv2llvm::liftIntBinaryW(unsigned opcode) {
  auto i32ty = getIntTy(32);
  auto a = readFromRegOperand(1);
  auto b = readFromRegOperand(2);
  auto a32 = createTrunc(a, i32ty);
  auto b32 = createTrunc(b, i32ty);
  Value *res{nullptr};
  switch (opcode) {
  case RISCV::ADDW:
    res = createAdd(a32, b32);
    break;
  case RISCV::SUBW:
    res = createSub(a32, b32);
    break;
  case RISCV::SRLW:
    res = createMaskedLShr(a32, b32);
    break;
  case RISCV::SLLW:
    res = createMaskedShl(a32, b32);
    break;
  case RISCV::SRAW:
    res = createMaskedAShr(a32, b32);
    break;
  default:
    assert(false);
  }
  updateOutputReg(res, /*SExt=*/true);
}

void riscv2llvm::liftADDI() {
  if (CurInst->getOperand(2).isImm()) {
    auto a = readFromRegOperand(1);
    auto imm = readFromImmOperand(2, 12, 64);
    updateOutputReg(createAdd(a, imm));
  } else {
    Value *ptr = getPointerFromMCExpr();
    updateOutputReg(ptr);
  }
}

void riscv2llvm::liftIntBinaryImm(unsigned opcode) {
  auto a = readFromRegOperand(1);
  auto b = readFromImmOperand(2, 12, 64);
  Value *res{nullptr};
  switch (opcode) {
  case RISCV::ANDI:
    res = createAnd(a, b);
    break;
  case RISCV::XORI:
    res = createXor(a, b);
    break;
  case RISCV::ORI:
    res = createOr(a, b);
    break;
  case RISCV::SLLI:
    res = createMaskedShl(a, b);
    break;
  case RISCV::SRAI:
    res = createMaskedAShr(a, b);
    break;
  case RISCV::SRLI:
    res = createMaskedLShr(a, b);
    break;
  default:
    assert(false);
  }
  updateOutputReg(res);
}

void riscv2llvm::liftADDIW() {
  auto a = readFromRegOperand(1);
  auto b = readFromImmOperand(2, 12, 32);
  auto a32 = createTrunc(a, getIntTy(32));
  auto res = createAdd(a32, b);
  updateOutputReg(res, /*SExt=*/true);
}

void riscv2llvm::liftShiftImmW(unsigned opcode) {
  auto a = readFromRegOperand(1);
  auto a32 = createTrunc(a, getIntTy(32));
  auto imm_op = CurInst->getOperand(2);
  auto imm_int = imm_op.getImm() & ((1U << 5) - 1);
  auto imm = getUnsignedIntConst(imm_int, 32);
  Value *res{nullptr};
  switch (opcode) {
  case RISCV::SLLIW:
    res = createMaskedShl(a32, imm);
    break;
  case RISCV::SRAIW:
    res = createMaskedAShr(a32, imm);
    break;
  case RISCV::SRLIW:
    res = createMaskedLShr(a32, imm);
    break;
  default:
    assert(false);
  }
  updateOutputReg(res, /*SExt=*/true);
}

// slt, sltu, slti, sltiu
void riscv2llvm::liftSetLessThan(CmpInst::Predicate pred, bool isImm) {
  auto a = readFromRegOperand(1);
  auto b = isImm ? readFromImmOperand(2, 12, 64) : readFromRegOperand(2);
  auto res = createICmp(pred, a, b);
  auto resExt = createZExt(res, getIntTy(64));
  updateOutputReg(resExt);
}

/*
 * Zicond extension instructions
 */

void riscv2llvm::liftCZero(bool ifZero) {
  auto value = readFromRegOperand(1);
  auto condition = readFromRegOperand(2);
  auto zero = getUnsignedIntConst(0, 64);
  auto isZero = createICmp(ICmpInst::Predicate::ICMP_EQ, condition, zero);
  if (ifZero)
    updateOutputReg(createSelect(isZero, zero, value));
  else
    updateOutputReg(createSelect(isZero, value, zero));
}

/*
 * M extension instructions
 */

void riscv2llvm::liftMulH(unsigned opcode) {
  auto i128ty = getIntTy(128);
  auto a = readFromRegOperand(1);
  auto b = readFromRegOperand(2);
  Value *ax{nullptr}, *bx{nullptr};
  if (opcode == RISCV::MULHU)
    ax = createZExt(a, i128ty);
  else
    ax = createSExt(a, i128ty);
  if (opcode == RISCV::MULH)
    bx = createSExt(b, i128ty);
  else
    bx = createZExt(b, i128ty);
  auto res = createMul(ax, bx);
  Value *resShift{nullptr};
  if (opcode == RISCV::MULHU)
    resShift = createRawLShr(res, getUnsignedIntConst(64, 128));
  else
    resShift = createRawAShr(res, getUnsignedIntConst(64, 128));
  updateOutputReg(createTrunc(resShift, getIntTy(64)));
}

void riscv2llvm::liftMul(unsigned opcode) {
  auto a = readFromRegOperand(1);
  auto b = readFromRegOperand(2);
  Value *res{nullptr};
  switch (opcode) {
  case RISCV::MUL:
    res = createMul(a, b);
    break;
  case RISCV::MULW: {
    auto a32 = createTrunc(a, getIntTy(32));
    auto b32 = createTrunc(b, getIntTy(32));
    res = createMul(a32, b32);
    break;
  }
  default:
    assert(false);
  }
  updateOutputReg(res, /*SExt=*/true);
}

void riscv2llvm::liftDivRem(unsigned opcode) {
  auto a = readFromRegOperand(1);
  auto b = readFromRegOperand(2);
  Value *lhs{nullptr}, *rhs{nullptr};
  uint64_t size{-1UL};
  switch (opcode) {
  case RISCV::DIV:
  case RISCV::DIVU:
  case RISCV::REM:
  case RISCV::REMU:
    size = 64;
    lhs = a;
    rhs = b;
    break;
  case RISCV::DIVW:
  case RISCV::DIVUW:
  case RISCV::REMW:
  case RISCV::REMUW:
    size = 32;
    lhs = createTrunc(a, getIntTy(32));
    rhs = createTrunc(b, getIntTy(32));
    break;
  default:
    assert(false);
  }

  auto allOnes = getAllOnesConst(size);
  auto intMin = getSignedMinConst(size);

  Value *res{nullptr};
  switch (opcode) {
  case RISCV::DIV:
  case RISCV::DIVW:
    res = createCheckedSDiv(lhs, rhs, allOnes, intMin);
    break;
  case RISCV::DIVU:
  case RISCV::DIVUW:
    res = createCheckedUDiv(lhs, rhs, allOnes);
    break;
  case RISCV::REM:
  case RISCV::REMW:
    res = createCheckedSRem(lhs, rhs, lhs, getUnsignedIntConst(0, size));
    break;
  case RISCV::REMU:
  case RISCV::REMUW:
    res = createCheckedURem(lhs, rhs, lhs);
    break;
  default:
    assert(false);
  }
  updateOutputReg(res, /*SExt=*/true);
}

/*
 * B extension instructions
 */

void riscv2llvm::liftAddUW() {
  auto a = readFromRegOperand(1);
  auto b = readFromRegOperand(2);
  auto a32 = createTrunc(a, getIntTy(32));
  auto ax = createZExt(a32, getIntTy(64));
  auto res = createAdd(b, ax);
  updateOutputReg(res);
}

// clz, cpop, ctz, and their W forms
void riscv2llvm::liftBitCount(unsigned opcode) {
  auto a = readFromRegOperand(1);
  Value *res{nullptr};
  switch (opcode) {
  case RISCV::CLZ:
    res = createCtlz(a);
    break;
  case RISCV::CLZW:
    res = createCtlz(createTrunc(a, getIntTy(32)));
    break;
  case RISCV::CPOP:
    res = createCtPop(a);
    break;
  case RISCV::CPOPW:
    res = createCtPop(createTrunc(a, getIntTy(32)));
    break;
  case RISCV::CTZ:
    res = createCttz(a);
    break;
  case RISCV::CTZW:
    res = createCttz(createTrunc(a, getIntTy(32)));
    break;
  default:
    assert(false);
  }
  updateOutputReg(res, /*SExt=*/true);
}

// single-bit and rotate instructions with a register shift amount
void riscv2llvm::liftBitManip(unsigned opcode) {
  auto i32ty = getIntTy(32);
  auto a = readFromRegOperand(1);
  auto b = readFromRegOperand(2);
  auto mask = getUnsignedIntConst(0b111111, 64);
  auto shamt = createAnd(b, mask);
  auto bit = createRawShl(getUnsignedIntConst(1, 64), shamt);
  Value *res{nullptr};
  switch (opcode) {
  case RISCV::BSET:
    res = createOr(a, bit);
    break;
  case RISCV::ROL:
    res = createFShl(a, a, shamt);
    break;
  case RISCV::ROLW: {
    auto a32 = createTrunc(a, i32ty);
    res = createFShl(a32, a32, createTrunc(shamt, i32ty));
    break;
  }
  case RISCV::ROR:
    res = createFShr(a, a, shamt);
    break;
  case RISCV::RORW: {
    auto a32 = createTrunc(a, i32ty);
    res = createFShr(a32, a32, createTrunc(shamt, i32ty));
    break;
  }
  case RISCV::BCLR:
    res = createAnd(a, createNot(bit));
    break;
  case RISCV::BEXT: {
    auto shifted = createMaskedLShr(a, shamt);
    res = createAnd(shifted, getUnsignedIntConst(1, 64));
    break;
  }
  case RISCV::BINV:
    res = createXor(a, bit);
    break;
  default:
    assert(false);
  }
  updateOutputReg(res, /*SExt=*/true);
}

// instructions with a 6-bit, unsigned immediate
void riscv2llvm::liftBitManipImm(unsigned opcode) {
  auto a = readFromRegOperand(1);
  auto op = CurInst->getOperand(2);
  assert(op.isImm());
  auto shamt = op.getImm() & 0b111111;

  Value *res{nullptr};
  switch (opcode) {
  case RISCV::BSETI:
    res = createOr(a, getUnsignedIntConst(1UL << shamt, 64));
    break;
  case RISCV::RORI:
    res = createFShr(a, a, getUnsignedIntConst(shamt, 64));
    break;
  case RISCV::RORIW: {
    auto a32 = createTrunc(a, getIntTy(32));
    res = createFShr(a32, a32, getUnsignedIntConst(shamt, 32));
    break;
  }
  case RISCV::BCLRI:
    res = createAnd(a, getUnsignedIntConst(~(1UL << shamt), 64));
    break;
  case RISCV::BEXTI: {
    auto shifted = createMaskedLShr(a, getUnsignedIntConst(shamt, 64));
    res = createAnd(shifted, getUnsignedIntConst(1, 64));
    break;
  }
  case RISCV::BINVI:
    res = createXor(a, getUnsignedIntConst(1UL << shamt, 64));
    break;
  case RISCV::SLLI_UW: {
    auto a32 = createTrunc(a, getIntTy(32));
    auto ax = createZExt(a32, getIntTy(64));
    res = createMaskedShl(ax, getUnsignedIntConst(shamt, 64));
    break;
  }
  default:
    assert(false);
  }
  updateOutputReg(res, /*SExt=*/true);
}

void riscv2llvm::liftOrcB() {
  auto a = readFromRegOperand(1);

  // smear byte to LSB
  auto t1 = createRawLShr(a, getUnsignedIntConst(1, 64));
  auto t1m = createAnd(t1, getUnsignedIntConst(0x7F7F7F7F7F7F7F7F, 64));
  auto s1 = createOr(a, t1m);
  auto t2 = createRawLShr(s1, getUnsignedIntConst(2, 64));
  auto t2m = createAnd(t2, getUnsignedIntConst(0x3F3F3F3F3F3F3F3F, 64));
  auto s2 = createOr(s1, t2m);
  auto t3 = createRawLShr(s2, getUnsignedIntConst(4, 64));
  auto t3m = createAnd(t3, getUnsignedIntConst(0x0F0F0F0F0F0F0F0F, 64));
  auto s3 = createOr(s2, t3m);

  // extract LSB
  auto bits = createAnd(s3, getUnsignedIntConst(0x0101010101010101, 64));

  // scale any 0x01 to 0xFF
  auto res = createMul(bits, getUnsignedIntConst(0xFF, 64));
  updateOutputReg(res);
}

// rev8, sext.b, sext.h, zext.h
void riscv2llvm::liftIntUnary(unsigned opcode) {
  auto a = readFromRegOperand(1);

  Value *res{nullptr};
  switch (opcode) {
  case RISCV::REV8_RV64:
    res = createBSwap(a);
    break;
  case RISCV::BREV8:
    // reverse the bits within each byte, leaving the bytes in place
    res = createBSwap(createBitReverse(a));
    break;
  case RISCV::SEXT_B:
    res = createTrunc(a, getIntTy(8));
    break;
  case RISCV::SEXT_H:
    res = createTrunc(a, getIntTy(16));
    break;
  case RISCV::ZEXT_H_RV64:
    res = createZExt(createTrunc(a, getIntTy(16)), getIntTy(64));
    break;
  default:
    assert(false);
  }
  updateOutputReg(res, /*SExt=*/true);
}

void riscv2llvm::liftMinMax(unsigned opcode) {
  auto a = readFromRegOperand(1);
  auto b = readFromRegOperand(2);
  Value *res{nullptr};
  switch (opcode) {
  case RISCV::MIN:
    res = createSMin(a, b);
    break;
  case RISCV::MINU:
    res = createUMin(a, b);
    break;
  case RISCV::MAX:
    res = createSMax(a, b);
    break;
  case RISCV::MAXU:
    res = createUMax(a, b);
    break;
  default:
    assert(false);
  }
  updateOutputReg(res);
}

// andn, orn, xnor
void riscv2llvm::liftLogicNot(unsigned opcode) {
  auto a = readFromRegOperand(1);
  auto b = readFromRegOperand(2);

  Value *res{nullptr};
  switch (opcode) {
  case RISCV::ANDN:
    res = createAnd(a, createNot(b));
    break;
  case RISCV::ORN:
    res = createOr(a, createNot(b));
    break;
  case RISCV::XNOR:
    res = createNot(createXor(a, b));
    break;
  default:
    assert(false);
  }
  updateOutputReg(res);
}

/*
 * Zbkb and Zbc instructions
 */

// pack, packh, packw: concatenate the low halves (or low bytes, for packh)
// of rs1 and rs2, with rs1 in the low part
void riscv2llvm::liftPack(unsigned opcode) {
  unsigned half{0}, width{0};
  switch (opcode) {
  case RISCV::PACK:
    half = 32;
    width = 64;
    break;
  case RISCV::PACKH:
    half = 8;
    width = 64;
    break;
  case RISCV::PACKW:
    half = 16;
    width = 32;
    break;
  default:
    assert(false);
  }
  auto a = readFromRegOperand(1);
  auto b = readFromRegOperand(2);
  auto halfTy = getIntTy(half);
  auto ty = getIntTy(width);
  auto lo = createZExt(createTrunc(a, halfTy), ty);
  auto hi = createZExt(createTrunc(b, halfTy), ty);
  auto res = createOr(lo, createRawShl(hi, getUnsignedIntConst(half, width)));
  // packh zero-extends its 16-bit result (done above, since width is 64);
  // packw sign-extends its 32-bit result
  updateOutputReg(res, /*SExt=*/true);
}

// clmul returns the low 64 bits of the 128-bit carry-less product, clmulh
// bits 127:64, and clmulr bits 126:63
void riscv2llvm::liftClmul(unsigned opcode) {
  auto a = readFromRegOperand(1);
  auto b = readFromRegOperand(2);
  if (opcode == RISCV::CLMUL) {
    updateOutputReg(createClmul(a, b));
    return;
  }
  auto i128 = getIntTy(128);
  auto prod = createClmul(createZExt(a, i128), createZExt(b, i128));
  unsigned shamt = opcode == RISCV::CLMULH ? 64 : 63;
  auto shifted = createRawLShr(prod, getUnsignedIntConst(shamt, 128));
  updateOutputReg(createTrunc(shifted, getIntTy(64)));
}

// sh{1,2,3}add and their .uw forms
void riscv2llvm::liftShAdd(unsigned shamt, bool isUW) {
  auto a = readFromRegOperand(1);
  auto b = readFromRegOperand(2);
  auto index =
      isUW ? createZExt(createTrunc(a, getIntTy(32)), getIntTy(64)) : a;
  auto shifted = createMaskedShl(index, getUnsignedIntConst(shamt, 64));
  updateOutputReg(createAdd(shifted, b));
}

/*
 * jump tables; see mc2llvm::findDispatches(). llc dispatches through a
 * jump table of absolute addresses like this:
 *
 *   lui    a2, %hi(.LJTI0_0)
 *   addi   a2, a2, %lo(.LJTI0_0)
 *   sh2add a0, a0, a2
 *   lw     a0, 0(a0)
 *   jr     a0
 */
optional<unsigned> riscv2llvm::jtBranchReg(const MCInst &CI) {
  auto I = uncompressed(CI);
  if (I.getOpcode() == RISCV::JALR && I.getOperand(0).getReg() == RISCV::X0 &&
      I.getOperand(1).getReg() != RISCV::X1)
    return I.getOperand(1).getReg();
  return nullopt;
}

// jalr ignores bit 0 of the address
Value *riscv2llvm::jtBranchAddress(Value *target) {
  return createAnd(target, getSignedIntConst(-2, 64));
}

optional<pair<unsigned, mc2llvm::JTVal>>
riscv2llvm::jtTransfer(const MCInst &CI, const JTState &S) {
  auto I = uncompressed(CI);
  auto reg = [&](unsigned idx) -> const JTVal * {
    auto &op = I.getOperand(idx);
    return op.isReg() ? jtLookup(S, op.getReg()) : nullptr;
  };
  auto isBase = [](const JTVal *v) {
    return v && (v->kind == JTVal::Base || v->kind == JTVal::BasePlus);
  };
  auto dst = [&]() { return I.getOperand(0).getReg(); };

  switch (I.getOpcode()) {
  case RISCV::ADDI:
    // addi a2, a2, %lo(.LJTI0_0) completes the address that lui began
    if (auto sym = operandSymbol(I.getOperand(2)))
      return pair{dst(), JTVal{JTVal::Base, *sym}};
    if (auto *v = reg(1); v && I.getOperand(2).getImm() == 0)
      return pair{dst(), *v};
    if (auto *v = reg(1); isBase(v))
      return pair{dst(), JTVal{JTVal::BasePlus, v->sym}};
    return nullopt;

  case RISCV::ADD:
    if (auto *v = reg(1); isBase(v))
      return pair{dst(), JTVal{JTVal::BasePlus, v->sym}};
    if (auto *v = reg(2); isBase(v))
      return pair{dst(), JTVal{JTVal::BasePlus, v->sym}};
    return nullopt;

  // shNadd rd, rs1, rs2 is (rs1 << N) + rs2
  case RISCV::SH1ADD:
  case RISCV::SH2ADD:
  case RISCV::SH3ADD:
    if (auto *v = reg(2); isBase(v))
      return pair{dst(), JTVal{JTVal::BasePlus, v->sym}};
    return nullopt;

  case RISCV::LB:
  case RISCV::LBU:
  case RISCV::LH:
  case RISCV::LHU:
  case RISCV::LW:
  case RISCV::LWU:
  case RISCV::LD:
    if (auto *v = reg(1); isBase(v))
      return pair{dst(), JTVal{JTVal::Entry, v->sym}};
    return nullopt;

  default:
    return nullopt;
  }
}
