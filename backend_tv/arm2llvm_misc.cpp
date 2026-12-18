#include "backend_tv/arm2llvm.h"

#include "Target/AArch64/MCTargetDesc/AArch64MCAsmInfo.h"

using namespace lifter;
using namespace llvm;

// as nops, these would let code return to a signed address, or authenticate
// with the wrong modifier
void arm2llvm::rejectPointerAuth() {
  *out << "\nERROR: pointer authentication is not supported\n\n";
  out->flush();
  exit(-1);
}

void arm2llvm::lift_adrp() {
  assert(CurInst->getOperand(0).isReg());
  auto &op = CurInst->getOperand(1);
  if (!op.isExpr()) {
    *out << "\nERROR: ADRP with a numeric offset is not supported\n\n";
    exit(-1);
  }
  auto sym = decodeSymbolOperand(op.getExpr());
  if (sym.specifier != AArch64::S_ABS_PAGE &&
      sym.specifier != AArch64::S_ABS_PAGE_NC &&
      sym.specifier != AArch64::S_GOT_PAGE) {
    *out << "\nERROR: ADRP with this relocation specifier is not "
            "supported\n\n";
    exit(-1);
  }
  lookupSymbol(sym.name); // exits if the symbol doesn't exist
  // rather than the real page address, write an arbitrary value that the
  // :lo12: (or :got_lo12:) instruction completing the address checks for;
  // see getSymbolAddress(). any other use of the register sees a value
  // unrelated to the address, and so fails to verify
  updateOutputReg(getHiTag(pageTagName(sym)));
}

// what an ADRP and the instruction that completes its address have to agree
// on: whether this is the symbol or its GOT entry, the symbol, and the offset
std::string arm2llvm::pageTagName(const SymbolOperand &sym) {
  bool got = sym.specifier == AArch64::S_GOT_PAGE ||
             sym.specifier == AArch64::S_GOT_LO12;
  return (got ? "%got_page " : "%page ") + sym.name + "+" +
         std::to_string(sym.offset);
}

// the address that a :lo12: (or :got_lo12:) operand completes. the pointer
// comes from the symbol, which keeps its provenance; the base register only
// has to hold the tag that the matching ADRP wrote. the caller handles the
// returned specifier, which is S_LO12 or S_GOT_LO12
std::pair<Value *, uint16_t> arm2llvm::getSymbolAddress(int baseIdx,
                                                        int symIdx) {
  auto *expr = CurInst->getOperand(symIdx).getExpr();
  auto sym = decodeSymbolOperand(expr);
  if (sym.specifier != AArch64::S_LO12 &&
      sym.specifier != AArch64::S_GOT_LO12) {
    *out << "\nERROR: symbol operand without :lo12: or :got_lo12: is not "
            "supported\n\n";
    exit(-1);
  }
  assertSame(readFromRegTyped(CurInst->getOperand(baseIdx).getReg(),
                              getIntTy(64)),
             getHiTag(pageTagName(sym)));
  return getExprVar(expr);
}

// ADR Xd, label: Xd = PC + offset, where the label is within 1 MiB. the
// label names a global (plus an offset), whose address is the lifted
// global's, or a code label, whose address is codeBase plus its offset
// (see getCodeBase())
void arm2llvm::lift_adr() {
  auto &op = CurInst->getOperand(1);
  if (!op.isExpr()) {
    *out << "\nERROR: ADR with a numeric PC-relative offset is not "
            "supported\n\n";
    exit(-1);
  }
  if (auto sym = operandSymbol(op); sym && isCodeLabel(*sym)) {
    auto decoded = decodeSymbolOperand(op.getExpr());
    if (decoded.specifier != AArch64::S_None &&
        decoded.specifier != AArch64::S_ABS) {
      *out << "\nERROR: ADR with a relocation specifier is not supported\n\n";
      exit(-1);
    }
    uint64_t off = Str->MF.labelOffsets.lookup(*sym) + decoded.offset;
    updateOutputReg(createAdd(getCodeBase(), getUnsignedIntConst(off, 64)));
    return;
  }
  auto [addr, specifier] = getExprVar(op.getExpr());
  // the assembler marks a bare label as S_ABS
  if (specifier != AArch64::S_None && specifier != AArch64::S_ABS) {
    *out << "\nERROR: ADR with a relocation specifier is not supported\n\n";
    exit(-1);
  }
  updateOutputReg(addr);
}

// MOVZ/MOVN/MOVK can carry a relocation instead of an immediate, e.g.
// "movk x0, #:prel_g3:global+4294967296" for tagged globals or the
// :abs_gN: sequences of the large code model. we don't model these
// relocations, so reject them rather than lifting garbage
void arm2llvm::rejectSymbolicMovImm(int idx) {
  if (CurInst->getOperand(idx).isExpr()) {
    *out << "\nERROR: "
         << (std::string)InstPrinter->getOpcodeName(CurInst->getOpcode())
         << " with a relocation operand is not supported\n\n";
    exit(-1);
  }
}

void arm2llvm::lift_movk(unsigned opcode) {
  rejectSymbolicMovImm(2);
  auto size = getOperandRegSize(0);
  auto dest = readFromOperand(1);
  auto lhs = readFromOperand(2, size);
  lhs = regShift(lhs, getImm(3));

  uint64_t bitmask;
  auto shift_amt = getImm(3);

  if (opcode == AArch64::MOVKWi) {
    assert(shift_amt == 0 || shift_amt == 16);
    bitmask = (shift_amt == 0) ? 0xffff0000 : 0x0000ffff;
  } else {
    assert(shift_amt == 0 || shift_amt == 16 || shift_amt == 32 ||
           shift_amt == 48);
    bitmask = ~(((uint64_t)0xffff) << shift_amt);
  }

  auto bottom_bits = getUnsignedIntConst(bitmask, size);
  auto cleared = createAnd(dest, bottom_bits);
  auto ident = createOr(cleared, lhs);
  updateOutputReg(ident);
}

void arm2llvm::lift_movn() {
  assert(CurInst->getOperand(0).isReg());
  rejectSymbolicMovImm(1);
  assert(CurInst->getOperand(1).isImm());
  assert(CurInst->getOperand(2).isImm());

  auto lhs = readFromOperand(1, getOperandRegSize(0));
  lhs = regShift(lhs, getImm(2));
  auto not_lhs = createNot(lhs);

  updateOutputReg(not_lhs);
}

void arm2llvm::lift_movz() {
  assert(CurInst->getOperand(0).isReg());
  rejectSymbolicMovImm(1);
  assert(CurInst->getOperand(1).isImm());
  auto op = readFromOperand(1, getOperandRegSize(0));
  updateOutputReg(regShift(op, getImm(2)));
}

// FPSR is not modeled. In particular, saturating instructions (SQADD,
// UQSUB, SQXTN, SQSHL, SQRDMULH, SQABS, etc.) do not set the cumulative
// saturation bit FPSR.QC, and floating-point instructions do not set the
// cumulative exception bits (IDC, IXC, UFC, OFC, DZC, IOC). This is sound
// because AAPCS64 says these fields "are not preserved across a public
// interface and may have any value on entry to a subroutine," so they are
// not part of the state that we check, and because MRS and MSR reject
// every system register except NZCV, so lifted code can never observe the
// missing updates. If MRS/MSR of FPSR is ever supported, this needs to be
// revisited.
//
// https://developer.arm.com/documentation/ddi0595/2021-06/AArch64-Registers/NZCV--Condition-Flags
void arm2llvm::lift_mrs() {
  auto imm = getImm(1);
  if (imm != 55824) {
    *out << "\nERROR: NZCV is the only supported case for MRS\n\n";
    exit(-1);
  }

  auto i64 = getIntTy(64);
  auto N = createZExt(getN(), i64);
  auto Z = createZExt(getZ(), i64);
  auto C = createZExt(getC(), i64);
  auto V = createZExt(getV(), i64);

  auto newN = createMaskedShl(N, getUnsignedIntConst(31, 64));
  auto newZ = createMaskedShl(Z, getUnsignedIntConst(30, 64));
  auto newC = createMaskedShl(C, getUnsignedIntConst(29, 64));
  auto newV = createMaskedShl(V, getUnsignedIntConst(28, 64));

  Value *res = getUnsignedIntConst(0, 64);
  res = createOr(res, newN);
  res = createOr(res, newZ);
  res = createOr(res, newC);
  res = createOr(res, newV);
  updateOutputReg(res);
}

// https://developer.arm.com/documentation/ddi0595/2021-06/AArch64-Registers/NZCV--Condition-Flags
void arm2llvm::lift_msr() {
  auto imm = getImm(0);
  if (imm != 55824) {
    *out << "\nERROR: NZCV is the only supported case for MSR\n\n";
    exit(-1);
  }

  auto i64_0 = getUnsignedIntConst(0, 64);
  auto i64_1 = getUnsignedIntConst(1, 64);

  auto Nmask = createMaskedShl(i64_1, getUnsignedIntConst(31, 64));
  auto Zmask = createMaskedShl(i64_1, getUnsignedIntConst(30, 64));
  auto Cmask = createMaskedShl(i64_1, getUnsignedIntConst(29, 64));
  auto Vmask = createMaskedShl(i64_1, getUnsignedIntConst(28, 64));

  auto reg = readFromOperand(1);
  auto Nval = createAnd(Nmask, reg);
  auto Zval = createAnd(Zmask, reg);
  auto Cval = createAnd(Cmask, reg);
  auto Vval = createAnd(Vmask, reg);

  setN(createICmp(ICmpInst::Predicate::ICMP_NE, Nval, i64_0));
  setZ(createICmp(ICmpInst::Predicate::ICMP_NE, Zval, i64_0));
  setC(createICmp(ICmpInst::Predicate::ICMP_NE, Cval, i64_0));
  setV(createICmp(ICmpInst::Predicate::ICMP_NE, Vval, i64_0));
}
