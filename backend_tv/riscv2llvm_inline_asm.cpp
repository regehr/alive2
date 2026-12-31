/*
 * source-side inline asm, the RISC-V hooks; see mc2llvm_inline_asm.cpp
 * for how they fit together
 *
 * RISC-V specifics: an FP output narrower than 64 bits must be properly
 * NaN-boxed when the asm finishes, or the source is UB. vtype is unknown
 * as an asm begins, so an asm with vector instructions needs its own
 * vset{i}vli.
 */

#include "backend_tv/riscv2llvm.h"

#include "llvm/Support/MathExtras.h"

#define GET_REGINFO_ENUM
#include "Target/RISCV/RISCVGenRegisterInfo.inc"

using namespace std;
using namespace lifter;
using namespace llvm;

namespace {

// ABI register names, which are what RISCVAsmPrinter prints by default
const char *const gprNames[32] = {
    "zero", "ra", "sp", "gp", "tp",  "t0",  "t1", "t2", "s0", "s1", "a0",
    "a1",   "a2", "a3", "a4", "a5",  "a6",  "a7", "s2", "s3", "s4", "s5",
    "s6",   "s7", "s8", "s9", "s10", "s11", "t3", "t4", "t5", "t6"};

const char *const fprNames[32] = {
    "ft0", "ft1", "ft2",  "ft3",  "ft4", "ft5", "ft6",  "ft7",
    "fs0", "fs1", "fa0",  "fa1",  "fa2", "fa3", "fa4",  "fa5",
    "fa6", "fa7", "fs2",  "fs3",  "fs4", "fs5", "fs6",  "fs7",
    "fs8", "fs9", "fs10", "fs11", "ft8", "ft9", "ft10", "ft11"};

bool isGPRType(Type *ty) {
  return ty->isPointerTy() ||
         (ty->isIntegerTy() && ty->getIntegerBitWidth() <= 64);
}

bool isFPRType(Type *ty) {
  return ty->isHalfTy() || ty->isFloatTy() || ty->isDoubleTy();
}

} // namespace

unique_ptr<mc2llvm>
riscv2llvm::createInlineAsmLifter(Function *fn, unique_ptr<MemoryBuffer> MB,
                                  unordered_map<unsigned, Instruction *> &lm) {
  return make_unique<riscv2llvm>(fn, std::move(MB), lm, out, TM,
                                 LiftOptions{.optimizeTgt = opts.optimizeTgt});
}

// an ABI name, xN / fN / vN, or fp. an FPR may also carry the suffix of
// one of LLVM's register names, as in f10_d
optional<mc2llvm::AsmReg> riscv2llvm::parseAsmRegName(StringRef name) {
  string n = name.lower();
  for (unsigned i = 0; i < 32; ++i)
    if (n == gprNames[i])
      return AsmReg{AsmGPR, i};
  if (n == "fp")
    return AsmReg{AsmGPR, 8};
  StringRef s(n);
  if (s.starts_with("f") &&
      (s.ends_with("_d") || s.ends_with("_f") || s.ends_with("_h")))
    s = s.drop_back(2);
  for (unsigned i = 0; i < 32; ++i)
    if (s == fprNames[i])
      return AsmReg{AsmFPR, i};
  unsigned idx;
  if (s.size() > 1 && !s.drop_front(1).getAsInteger(10, idx) && idx < 32) {
    if (s[0] == 'x')
      return AsmReg{AsmGPR, idx};
    if (s[0] == 'f')
      return AsmReg{AsmFPR, idx};
    if (s[0] == 'v')
      return AsmReg{AsmVR, idx};
  }
  return nullopt;
}

bool riscv2llvm::vetAsmFixedReg(AsmReg r, bool isClobber) {
  if (r.first != AsmGPR)
    return true;
  if (isClobber && (r.second == 2 || r.second == 3 || r.second == 4))
    asmError("clobbering sp, gp, or tp is not supported");
  if (!isClobber &&
      (r.second == 0 || r.second == 2 || r.second == 3 || r.second == 4))
    asmError("operands in zero, sp, gp, or tp are not supported");
  return true;
}

// memory, and control and status state that we don't check
bool riscv2llvm::isIgnoredAsmClobber(StringRef name) {
  static const set<string> ignored = {"memory", "dirflag", "fpsr",  "flags",
                                      "cc",     "vl",      "vtype", "vxrm",
                                      "vxsat",  "fflags",  "frm",   "fcsr"};
  return ignored.count(name.str());
}

// zero, sp, gp, and tp are never available, and neither is s0, which may
// be the frame pointer. v0 is left for masks, and vector groups start at
// v8 so that small programs look like the ones llc writes
vector<unsigned> riscv2llvm::asmRegPool(unsigned rc) {
  switch (rc) {
  case AsmGPR:
    return {10, 11, 12, 13, 14, 15, 16, 17, 5,  6,  7,  28, 29, 30,
            31, 1,  9,  18, 19, 20, 21, 22, 23, 24, 25, 26, 27};
  case AsmFPR:
    return {10, 11, 12, 13, 14, 15, 16, 17, 0,  1,  2,  3,  4,  5,  6,  7,
            28, 29, 30, 31, 8,  9,  18, 19, 20, 21, 22, 23, 24, 25, 26, 27};
  default: {
    vector<unsigned> pool;
    for (unsigned r = 8; r < 32; ++r)
      pool.push_back(r);
    for (unsigned r = 1; r < 8; ++r)
      pool.push_back(r);
    return pool;
  }
  }
}

bool riscv2llvm::classifyAsmConstraint(StringRef code, AsmOperand &op) {
  if (code == "r" || code == "cr" || code == "f" || code == "cf") {
    op.kind = AsmOperand::Reg;
    op.rc = code.ends_with("r") ? AsmGPR : AsmFPR;
    // cr and cf: one of the eight registers, x8-x15 or f8-f15, that
    // compressed instructions can encode
    if (code.starts_with("c")) {
      op.regLo = 8;
      op.regHi = 15;
    }
    return true;
  }
  if (code == "vr" || code == "vd" || code == "vm") {
    // vr is any group; vd excludes v0, which we never hand out anyway; vm
    // is v0, and holds a mask
    op.kind = AsmOperand::Reg;
    op.rc = AsmVR;
    if (code == "vm")
      op.reg = 0;
    return true;
  }
  // S: a symbolic address
  if (code == "S") {
    op.kind = AsmOperand::Sym;
    return true;
  }
  if (code == "A") {
    // RISC-V selects this the same way as m, as a base register and an
    // offset of zero
    op.kind = AsmOperand::Mem;
    return true;
  }
  if (code == "I" || code == "J" || code == "K") {
    op.kind = AsmOperand::Imm;
    return true;
  }
  return false;
}

optional<int64_t> riscv2llvm::asmImmediate(StringRef code, ConstantInt *v) {
  if ((code == "I" && !isInt<12>(v->getSExtValue())) ||
      (code == "J" && !v->isZero()) ||
      (code == "K" && !isUInt<5>(v->getZExtValue())))
    return nullopt;
  if (code == "K")
    return (int64_t)v->getZExtValue();
  if (code == "I")
    return v->getSExtValue();
  return mc2llvm::asmImmediate(code, v);
}

unsigned riscv2llvm::asmGroupSize(unsigned rc, Type *ty) {
  if (rc == AsmGPR)
    return isGPRType(ty) ? 1 : 0;
  if (rc == AsmFPR)
    return isFPRType(ty) ? 1 : 0;
  // how many vector registers a value of this type occupies, or 0 if it
  // isn't a vector LLVM maps directly onto a register group. this is the
  // same sizing the calling convention uses
  if (!ty->isVectorTy())
    return 0;
  auto loc = newCC(Type::getVoidTy(Ctx)).assignArg(ty);
  return loc.kind == ArgLoc::VectorGroup ? loc.limbs.size() : 0;
}

// following RISCVAsmPrinter::PrintAsmOperand and PrintAsmMemoryOperand
string riscv2llvm::printAsmOperand(const AsmOperand &op, char mod) {
  switch (op.kind) {
  case AsmOperand::Reg:
    if (op.rc == AsmVR) {
      if (mod == 0)
        return "v" + to_string(op.reg);
      break;
    }
    if (mod == 0 || mod == 'z')
      return op.rc == AsmGPR ? gprNames[op.reg] : fprNames[op.reg];
    if (mod == 'i')
      return "";
    if (mod == 'N')
      return to_string(op.reg);
    break;
  case AsmOperand::Imm:
    if (mod == 0)
      return to_string(op.imm);
    if (mod == 'z')
      return op.imm == 0 ? "zero" : to_string(op.imm);
    if (mod == 'i')
      return "i";
    break;
  case AsmOperand::Mem:
    if (mod == 0)
      return string("0(") + gprNames[op.reg] + ")";
    break;
  case AsmOperand::Sym:
    // z only changes how a zero immediate prints
    if (mod == 'z')
      return op.sym;
    if (mod == 'i')
      return "i";
    break;
  case AsmOperand::CondCode:
  case AsmOperand::Label:
    // planInlineAsm() prints labels itself and rejects condition codes
    llvm_unreachable("printAsmOperand(): a label or condition code");
  }
  asmError(string("unsupported operand modifier '") + mod + "'");
}

// the location of a vector operand, in the form the calling convention
// code uses
ArgLoc riscv2llvm::vectorGroupLoc(const AsmOperand &op) {
  ArgLoc loc;
  loc.kind = ArgLoc::VectorGroup;
  for (unsigned i = 0; i < op.nregs; ++i)
    loc.limbs.push_back(LimbLoc{true, op.reg + i, 0});
  return loc;
}

void riscv2llvm::createAsmMachineState() {
  createRegisterFile();
}

void riscv2llvm::writeAsmInput(const AsmOperand &op, Value *arg) {
  if (op.kind == AsmOperand::Reg && op.rc == AsmVR) {
    // as a caller would leave a vector argument: in the low bits of its
    // group, with the rest of the group unknown
    writeVectorArg(arg, vectorGroupLoc(op));
    return;
  }
  if (op.kind == AsmOperand::Reg && op.rc == AsmFPR) {
    updateFPReg(arg, RISCV::F0_Q + op.reg);
    return;
  }
  // a GPR, or a memory operand's address. inline asm inputs are
  // any-extended: bits above the value are unknown
  if (arg->getType()->isIntegerTy())
    arg = enforceSExtZExt(arg, false, false);
  createStore(arg, lookupReg(RISCV::X0 + op.reg));
}

vector<mc2llvm::AsmCheckedReg> riscv2llvm::asmPreservedRegs() {
  vector<AsmCheckedReg> regs;
  for (unsigned i = 1; i < 32; ++i)
    regs.push_back({{AsmGPR, i}, lookupReg(RISCV::X0 + i), 64});
  // only the low 64 bits of an FPR are architectural
  for (unsigned i = 0; i < 32; ++i)
    regs.push_back({{AsmFPR, i}, lookupFPReg(RISCV::F0_Q + i), 64});
  // not lookupVReg(): checking that asm preserves the vector registers
  // doesn't by itself make the result depend on VLEN
  for (unsigned i = 0; i < 32; ++i)
    regs.push_back({{AsmVR, i}, RegFile[RISCV::V0 + i], VLEN});
  return regs;
}

Value *riscv2llvm::readAsmOutput(const AsmOperand &op) {
  auto i64ty = getIntTy(64);
  assert(op.kind == AsmOperand::Reg);
  if (op.rc == AsmVR)
    return readVectorRet(cast<VectorType>(op.ty), vectorGroupLoc(op));
  if (op.rc == AsmFPR) {
    // on RISC-V, a value narrower than FLEN is held NaN-boxed, and llc
    // relies on that: it may move a half or float result with a wider
    // instruction, or return it as is. so an asm that leaves a narrow
    // result improperly boxed hasn't produced a value of that type, which
    // makes the source UB. FLEN is 64; the backing register's upper 64
    // bits aren't architectural
    auto width = getBitWidth(op.ty);
    if (width < 64) {
      auto bits = createLoad(i64ty, lookupFPReg(RISCV::F0_Q + op.reg));
      auto mask = ConstantInt::get(Ctx, APInt::getHighBitsSet(64, 64 - width));
      assertSame(createAnd(bits, mask), mask);
    }
    return readFromFPReg(RISCV::F0_Q + op.reg, op.ty);
  }
  if (op.ty->isPointerTy())
    return readFromReg(RISCV::X0 + op.reg, op.ty);
  return createTrunc(readFromReg(RISCV::X0 + op.reg, i64ty), op.ty);
}
