/*
 * source-side inline asm, the AArch64 hooks; see mc2llvm_inline_asm.cpp
 * for how they fit together
 *
 * AArch64 specifics: constraints follow AArch64TargetLowering
 * (getRegForInlineAsmConstraint, LowerAsmOperandForConstraint, and
 * LowerAsmOutputForConstraint), and operand printing follows
 * AArch64AsmPrinter::PrintAsmOperand, which prints a GPR as an X register
 * and an FP/SIMD register as a V register unless a modifier says
 * otherwise. condition code outputs ({@cc<cond>}) are supported. NZCV and
 * FPCR are neither inputs nor checked, and SVE registers are rejected.
 */

#include "backend_tv/arm2llvm.h"
#include "backend_tv/mc2llvm.h"

#include "Target/AArch64/MCTargetDesc/AArch64AddressingModes.h"
#include "Target/AArch64/MCTargetDesc/AArch64MCAsmInfo.h"

#include "llvm/ADT/StringSwitch.h"
#include "llvm/Support/MathExtras.h"

#include <set>
#include <string>
#include <vector>

using namespace std;
using namespace lifter;
using namespace llvm;

namespace {

// operands are never sp or the zero register: vetAsmFixedReg() rejects
// them, and the register pool doesn't hand them out
string xName(unsigned idx) {
  assert(idx <= 30);
  return "x" + to_string(idx);
}

string wName(unsigned idx) {
  assert(idx <= 30);
  return "w" + to_string(idx);
}

} // namespace

unsigned arm2llvm::asmGPR(unsigned idx) {
  if (idx <= 28)
    return AArch64::X0 + idx;
  if (idx == 29)
    return AArch64::FP;
  if (idx == 30)
    return AArch64::LR;
  // the zero register is never asked for: asmPreservedRegs() stops at sp
  assert(idx == AsmSP);
  return AArch64::SP;
}

unique_ptr<mc2llvm>
arm2llvm::createInlineAsmLifter(Function *fn, unique_ptr<MemoryBuffer> MB,
                                unordered_map<unsigned, Instruction *> &lm) {
  return make_unique<arm2llvm>(fn, std::move(MB), lm, out, Targ, DefaultTT,
                               DefaultCPU, DefaultFeatures);
}

// xN, wN, sp, wsp, xzr, wzr, fp, lr, ip0, and ip1 are GPRs; vN, qN, dN,
// sN, hN, and bN are FP/SIMD registers
optional<mc2llvm::AsmReg> arm2llvm::parseAsmRegName(StringRef name) {
  string n = name.lower();
  if (n == "sp" || n == "wsp")
    return AsmReg{AsmGPR, AsmSP};
  if (n == "xzr" || n == "wzr")
    return AsmReg{AsmGPR, AsmZR};
  if (n == "fp")
    return AsmReg{AsmGPR, 29};
  if (n == "lr")
    return AsmReg{AsmGPR, 30};
  if (n == "ip0")
    return AsmReg{AsmGPR, 16};
  if (n == "ip1")
    return AsmReg{AsmGPR, 17};
  StringRef s(n);
  unsigned idx;
  if (s.size() < 2 || s.drop_front(1).getAsInteger(10, idx))
    return nullopt;
  if ((s[0] == 'x' || s[0] == 'w') && idx <= 30)
    return AsmReg{AsmGPR, idx};
  if (StringRef("vqdshb").contains(s[0]) && idx < 32)
    return AsmReg{AsmFPR, idx};
  return nullopt;
}

bool arm2llvm::vetAsmFixedReg(AsmReg r, bool isClobber) {
  if (r.first != AsmGPR)
    return true;
  if (!isClobber && (r.second == AsmSP || r.second == AsmZR))
    asmError("operands in sp or the zero register are not supported");
  // llc reserves sp, so it ignores a clobber of it: the asm still has to
  // leave sp as it found it
  return r.second != AsmSP;
}

// memory, and status and control state that we don't check. dirflag and
// flags are x86 names that front ends add to every asm, and that llc
// ignores here
bool arm2llvm::isIgnoredAsmClobber(StringRef name) {
  static const set<string> ignored = {"memory", "cc",      "nzcv", "fpsr",
                                      "fpcr",   "dirflag", "flags"};
  return ignored.count(name.str());
}

// SP, XZR, the intra-procedure-call scratch registers x16 and x17, the
// platform register x18, FP, and LR are never handed out
vector<unsigned> arm2llvm::asmRegPool(unsigned rc) {
  vector<unsigned> pool;
  if (rc == AsmGPR) {
    for (unsigned r = 0; r <= 15; ++r)
      pool.push_back(r);
    for (unsigned r = 19; r <= 28; ++r)
      pool.push_back(r);
  } else {
    for (unsigned r = 0; r <= 7; ++r)
      pool.push_back(r);
    for (unsigned r = 16; r <= 31; ++r)
      pool.push_back(r);
    for (unsigned r = 8; r <= 15; ++r)
      pool.push_back(r);
  }
  return pool;
}

bool arm2llvm::classifyAsmConstraint(StringRef code, AsmOperand &op) {
  if (code == "r" || code == "Uci" || code == "Ucj") {
    op.kind = AsmOperand::Reg;
    op.rc = AsmGPR;
    // Uci and Ucj are the SME matrix index registers, w8-w11 and w12-w15
    if (code == "Uci") {
      op.regLo = 8;
      op.regHi = 11;
    } else if (code == "Ucj") {
      op.regLo = 12;
      op.regHi = 15;
    }
    return true;
  }
  if (code == "w" || code == "x") {
    op.kind = AsmOperand::Reg;
    op.rc = AsmFPR;
    // x is for the instructions that can only encode v0-v15, and takes a
    // 128-bit value
    if (code == "x") {
      if (op.ty->isScalableTy() || DL.getTypeSizeInBits(op.ty) != 128)
        asmError("the x constraint needs a 128-bit value");
      op.regHi = 15;
    }
    return true;
  }
  // S: a symbolic address
  if (code == "S") {
    op.kind = AsmOperand::Sym;
    return true;
  }
  if (code == "Q") {
    op.kind = AsmOperand::Mem;
    return true;
  }
  if (code.size() == 1 && StringRef("IJKLMNz").contains(code[0])) {
    op.kind = AsmOperand::Imm;
    return true;
  }
  // condition code outputs, as in LLVM's parseConstraintCode(); the
  // values are A64 condition encodings
  int cond = StringSwitch<int>(code)
                 .Case("{@cceq}", 0)
                 .Case("{@ccne}", 1)
                 .Case("{@cchs}", 2)
                 .Case("{@cccs}", 2)
                 .Case("{@cclo}", 3)
                 .Case("{@cccc}", 3)
                 .Case("{@ccmi}", 4)
                 .Case("{@ccpl}", 5)
                 .Case("{@ccvs}", 6)
                 .Case("{@ccvc}", 7)
                 .Case("{@cchi}", 8)
                 .Case("{@ccls}", 9)
                 .Case("{@ccge}", 10)
                 .Case("{@cclt}", 11)
                 .Case("{@ccgt}", 12)
                 .Case("{@ccle}", 13)
                 .Default(-1);
  if (cond >= 0) {
    if (!op.ty->isIntegerTy() || op.ty->getIntegerBitWidth() < 8 ||
        op.ty->getIntegerBitWidth() > 64)
      asmError("a condition code output needs an integer type of 8 to 64 "
               "bits");
    op.kind = AsmOperand::CondCode;
    op.cond = cond;
    return true;
  }
  return false;
}

// following AArch64TargetLowering::LowerAsmOperandForConstraint
optional<int64_t> arm2llvm::asmImmediate(StringRef code, ConstantInt *v) {
  uint64_t val = v->getZExtValue();
  auto movable = [](uint64_t x, unsigned bits) {
    for (unsigned shift = 0; shift < bits; shift += 16)
      if ((x & (0xFFFFULL << shift)) == x)
        return true;
    return false;
  };
  bool valid = true;
  switch (code[0]) {
  case 'z':
    valid = v->isZero();
    break;
  case 'I':
    valid = isUInt<12>(val) || isShiftedUInt<12, 12>(val);
    break;
  case 'J': {
    uint64_t neg = 0 - (uint64_t)v->getSExtValue();
    valid = isUInt<12>(neg) || isShiftedUInt<12, 12>(neg);
    break;
  }
  case 'K':
    valid = AArch64_AM::isLogicalImmediate(val, 32);
    break;
  case 'L':
    valid = AArch64_AM::isLogicalImmediate(val, 64);
    break;
  case 'M':
    valid = isUInt<32>(val) && (AArch64_AM::isLogicalImmediate(val, 32) ||
                               movable(val, 32) ||
                               movable(~(uint32_t)val & 0xFFFFFFFFULL, 32));
    break;
  case 'N':
    valid = AArch64_AM::isLogicalImmediate(val, 64) || movable(val, 64) ||
           movable(~val, 64);
    break;
  }
  if (!valid)
    return nullopt;
  // LowerAsmOperandForConstraint zero-extends I/K/L/M/N to i64;
  // J and the generic immediate constraints use the signed value.
  if (code.size() == 1 && StringRef("IKLMN").contains(code[0]))
    return (int64_t)val;
  if (code == "J")
    return v->getSExtValue();
  return mc2llvm::asmImmediate(code, v);
}

unsigned arm2llvm::asmGroupSize(unsigned rc, Type *ty) {
  if (ty->isScalableTy())
    return 0;
  // a float or double can go in a GPR too, as its bits
  if (rc == AsmGPR)
    return ty->isPointerTy() || ty->isFloatTy() || ty->isDoubleTy() ||
                   (ty->isIntegerTy() && ty->getIntegerBitWidth() <= 64)
               ? 1
               : 0;
  // FP/SIMD: 16, 32, 64, or 128 bits, but not half, which the lifter
  // doesn't support, and not a vector of i1
  if (ty->isFloatingPointTy())
    return ty->isFloatTy() || ty->isDoubleTy() ? 1 : 0;
  if (auto *vty = dyn_cast<VectorType>(ty)) {
    auto *elt = vty->getElementType();
    if (elt->isPointerTy() || elt->isIntegerTy(1) ||
        (elt->isFloatingPointTy() && !elt->isFloatTy() && !elt->isDoubleTy()))
      return 0;
  } else if (!ty->isIntegerTy()) {
    return 0;
  }
  auto bits = DL.getTypeSizeInBits(ty).getFixedValue();
  return bits == 16 || bits == 32 || bits == 64 || bits == 128 ? 1 : 0;
}

// following AArch64AsmPrinter::PrintAsmOperand and PrintAsmMemoryOperand
string arm2llvm::printAsmOperand(const AsmOperand &op, char mod) {
  switch (op.kind) {
  case AsmOperand::Reg:
    if (op.rc == AsmGPR) {
      if (mod == 0 || mod == 'x')
        return xName(op.reg);
      if (mod == 'w')
        return wName(op.reg);
      // AsmPrinter::PrintAsmOperand prints a register as an address
      if (mod == 'a')
        return "[" + xName(op.reg) + "]";
    } else {
      if (mod == 0)
        return "v" + to_string(op.reg);
      if (StringRef("bhsdq").contains(mod))
        return string(1, mod) + to_string(op.reg);
    }
    break;
  case AsmOperand::Imm:
    // z selects the zero register, which prints like any other GPR
    if (op.code == "z") {
      if (mod == 0 || mod == 'x')
        return "xzr";
      if (mod == 'w')
        return "wzr";
      break;
    }
    if ((mod == 'w' || mod == 'x') && op.imm == 0)
      return mod == 'w' ? "wzr" : "xzr";
    if (mod == 0 || StringRef("wxbhsdq").contains(mod))
      return to_string(op.imm);
    break;
  case AsmOperand::Mem:
    if (mod == 0 || mod == 'a')
      return "[" + xName(op.reg) + "]";
    break;
  case AsmOperand::Sym:
    // these modifiers print a symbol as is
    if (StringRef("wxbhsdqz").contains(mod))
      return op.sym;
    break;
  case AsmOperand::CondCode:
  case AsmOperand::Label:
    // planInlineAsm() prints labels itself and rejects condition codes
    llvm_unreachable("printAsmOperand(): a label or condition code");
  }
  asmError(string("unsupported operand modifier '") + mod + "'");
}

void arm2llvm::createAsmMachineState() {
  createRegisterFile();
}

void arm2llvm::writeAsmInput(const AsmOperand &op, Value *v) {
  if (op.kind == AsmOperand::Reg && op.rc == AsmFPR) {
    // the value goes in the low bits of its V register; the rest of the
    // register is unknown, rather than zero, since the asm can't rely on
    // what llc leaves there
    auto *storage = RegFile[AArch64::Q0 + op.reg];
    auto width = getBitWidth(v);
    Value *bits = v->getType()->isIntegerTy() ? v
                                              : createBitCast(v, getIntTy(width));
    if (width < 128) {
      auto *i128 = getIntTy(128);
      auto *old = createLoad(i128, storage);
      auto *high = createAnd(
          old, ConstantInt::get(Ctx, APInt::getHighBitsSet(128, 128 - width)));
      bits = createOr(high, createZExt(bits, i128));
    }
    createStore(bits, storage);
    return;
  }
  // a GPR, or a memory operand's address. inline asm inputs are
  // any-extended: bits above the value are unknown
  auto *storage = RegFile[asmGPR(op.reg)];
  if (v->getType()->isFloatingPointTy())
    v = createBitCast(v, getIntTy(getBitWidth(v)));
  if (v->getType()->isIntegerTy() && getBitWidth(v) < 64) {
    auto width = getBitWidth(v);
    auto *i64 = getIntTy(64);
    auto *junk = createZExt(createUnknownInt(64 - width), i64);
    v = createOr(createRawShl(junk, getUnsignedIntConst(width, 64)),
                 createZExt(v, i64));
  }
  createStore(v, storage);
}

vector<mc2llvm::AsmCheckedReg> arm2llvm::asmPreservedRegs() {
  vector<AsmCheckedReg> regs;
  for (unsigned i = 0; i <= AsmSP; ++i)
    regs.push_back({{AsmGPR, i}, RegFile[asmGPR(i)], 64});
  for (unsigned i = 0; i < 32; ++i)
    regs.push_back({{AsmFPR, i}, RegFile[AArch64::Q0 + i], 128});
  return regs;
}

Value *arm2llvm::readAsmOutput(const AsmOperand &op) {
  if (op.kind == AsmOperand::CondCode)
    // LLVM materializes these with a cset, then truncates or extends
    return createZExt(conditionHolds(op.cond), op.ty);
  assert(op.kind == AsmOperand::Reg);
  if (op.rc == AsmFPR) {
    auto width = getBitWidth(op.ty);
    Value *bits = createLoad(getIntTy(width), RegFile[AArch64::Q0 + op.reg]);
    return op.ty->isIntegerTy() ? bits : createBitCast(bits, op.ty);
  }
  auto *storage = RegFile[asmGPR(op.reg)];
  if (op.ty->isPointerTy())
    return createLoad(op.ty, storage);
  auto width = getBitWidth(op.ty);
  Value *bits = createTrunc(createLoad(getIntTy(64), storage), getIntTy(width));
  return op.ty->isIntegerTy() ? bits : createBitCast(bits, op.ty);
}
