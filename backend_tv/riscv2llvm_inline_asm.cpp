/*
 * source-side inline asm for RISC-V
 *
 * backend-tv checks that the assembly llc produced for a function refines
 * the function. when the function contains inline asm, llc copies the asm
 * text into its output, filling in the registers it allocated to the asm's
 * operands, and the target-side lifter lifts that like any other code.
 * this file gives the source the matching semantics: each inline asm call
 * is replaced by code lifted from the same asm text, with registers of our
 * own choosing, so that the refinement check covers everything llc does
 * around the asm -- placing inputs, collecting outputs, honoring clobbers,
 * and keeping its own values out of harm's way. the semantics of the
 * instructions themselves come from the same lifter on both sides, so
 * this doesn't validate those.
 *
 * for each inline asm call:
 *
 * 1. planInlineAsm() decodes the constraint string, picks a register for
 *    each register operand, and expands the asm template into assembly
 *    text, just as RISCVAsmPrinter would have printed it with our choices
 *
 * 2. a fresh riscv2llvm instance, in inline asm mode, lifts that text into
 *    a helper function whose type is the asm's own type. the helper places
 *    the inputs in their registers -- leaving every other register holding
 *    an unknown value, except sp, which points to the top of a scratch
 *    stack of its own -- runs the lifted instructions, and collects the
 *    outputs. before collecting them, it asserts that every register the
 *    asm doesn't declare as an output or clobber still holds its original
 *    value. an asm that breaks this contract makes the source UB
 *
 * 3. the helper is optimized like lifted target code, moved into the
 *    source module, and inlined in place of the asm call
 *
 * known limitations: the source always gives operands distinct registers,
 * so an asm that writes a non-earlyclobber output before it has read all
 * of its inputs -- which llc may legally put in the same register -- can
 * produce a false alarm. so can an asm that accesses memory it doesn't
 * declare, since llc may reorder memory accesses around it. an FP output
 * narrower than 64 bits must be properly NaN-boxed when the asm finishes,
 * or the source is UB. the asm may use the stack below sp, but its
 * scratch stack is fresh memory, so an asm that reaches above sp into its
 * caller's frame makes the source UB. symbol operands, asm goto, and
 * control flow out of the asm block (calls, returns, branches to other
 * labels) are rejected.
 */

#include "backend_tv/mc2llvm.h"
#include "backend_tv/riscv2llvm.h"
#include "llvm_util/llvm_optimizer.h"

#include "llvm/IR/InlineAsm.h"
#include "llvm/IR/Instructions.h"
#include "llvm/Support/MathExtras.h"
#include "llvm/Support/MemoryBuffer.h"
#include "llvm/Transforms/Utils/Cloning.h"
#include "llvm/Transforms/Utils/ValueMapper.h"

#include <cctype>
#include <set>
#include <string>
#include <vector>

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

// the order we hand out registers in. zero, sp, gp, and tp are never
// available, and neither is s0, which may be the frame pointer
const unsigned gprPool[] = {10, 11, 12, 13, 14, 15, 16, 17, 5,  6,
                            7,  28, 29, 30, 31, 1,  9,  18, 19, 20,
                            21, 22, 23, 24, 25, 26, 27};
const unsigned fprPool[] = {10, 11, 12, 13, 14, 15, 16, 17, 0,  1,  2,
                            3,  4,  5,  6,  7,  28, 29, 30, 31, 8,  9,
                            18, 19, 20, 21, 22, 23, 24, 25, 26, 27};

enum class RegClass { None, GPR, FPR, VR };

// parse a register name the way constraints and asm text spell them: an
// ABI name, xN / fN / vN, or fp. an FPR may also carry the suffix of one
// of LLVM's register names, as in f10_d
pair<RegClass, unsigned> parseRegName(StringRef name) {
  string n = name.lower();
  for (unsigned i = 0; i < 32; ++i)
    if (n == gprNames[i])
      return {RegClass::GPR, i};
  if (n == "fp")
    return {RegClass::GPR, 8};
  StringRef s(n);
  if (s.starts_with("f") &&
      (s.ends_with("_d") || s.ends_with("_f") || s.ends_with("_h")))
    s = s.drop_back(2);
  for (unsigned i = 0; i < 32; ++i)
    if (s == fprNames[i])
      return {RegClass::FPR, i};
  unsigned idx;
  if (s.size() > 1 && !s.drop_front(1).getAsInteger(10, idx) && idx < 32) {
    if (s[0] == 'x')
      return {RegClass::GPR, idx};
    if (s[0] == 'f')
      return {RegClass::FPR, idx};
    if (s[0] == 'v')
      return {RegClass::VR, idx};
  }
  return {RegClass::None, 0};
}

bool isGPRType(Type *ty) {
  return ty->isPointerTy() ||
         (ty->isIntegerTy() && ty->getIntegerBitWidth() <= 64);
}

bool isFPRType(Type *ty) {
  return ty->isHalfTy() || ty->isFloatTy() || ty->isDoubleTy();
}

} // namespace

// the location of a vector operand, in the form the calling convention
// code uses
ArgLoc riscv2llvm::vectorGroupLoc(const AsmOperand &op) {
  ArgLoc loc;
  loc.kind = ArgLoc::VectorGroup;
  for (unsigned i = 0; i < op.nregs; ++i)
    loc.limbs.push_back(LimbLoc{true, op.reg + i, 0});
  return loc;
}

void riscv2llvm::asmError(const string &msg) {
  *out << "\nERROR: inline asm: " << msg << "\n\n";
  out->flush();
  exit(-1);
}

riscv2llvm::AsmPlan riscv2llvm::planInlineAsm(CallInst &CI) {
  auto *IA = cast<InlineAsm>(CI.getCalledOperand());
  if (IA->getDialect() != InlineAsm::AD_ATT)
    asmError("only the default dialect is supported");
  if (IA->canThrow())
    asmError("unwinding asm is not supported");

  StringRef tmpl = IA->getAsmString();
  auto constraints = IA->ParseConstraints();

  AsmPlan plan;
  // registers we can't hand out to an operand
  set<unsigned> takenGPR{0, 2, 3, 4, 8}, takenFPR, takenVR;

  // the type of each template operand, in order
  vector<Type *> opTypes;
  {
    auto *retStruct = dyn_cast<StructType>(CI.getType());
    unsigned nextArg = 0, nextRet = 0;
    for (auto &c : constraints) {
      if (c.Type == InlineAsm::isClobber || c.Type == InlineAsm::isLabel)
        continue;
      if (c.Type == InlineAsm::isOutput && !c.isIndirect) {
        unsigned i = nextRet++;
        opTypes.push_back(retStruct ? retStruct->getElementType(i)
                                    : CI.getType());
      } else {
        opTypes.push_back(CI.getArgOperand(nextArg++)->getType());
      }
    }
  }

  // how many vector registers a value of this type occupies, or 0 if it
  // isn't a vector LLVM maps directly onto a register group. this is the
  // same sizing the calling convention uses
  auto vectorRegs = [&](Type *ty) -> unsigned {
    if (!ty->isVectorTy())
      return 0;
    auto loc = CCAssigner(CCAssigner::Target::RISCV64, DL,
                          Type::getVoidTy(Ctx))
                   .assignArg(ty);
    return loc.kind == ArgLoc::VectorGroup ? loc.limbs.size() : 0;
  };

  // registers the asm text names for itself: we must not pick one of
  // those, or the asm would see our operand where it expects its own
  // register
  {
    string tok;
    auto flush = [&]() {
      // v0.t is a mask operand
      StringRef t(tok);
      if (t.ends_with(".t"))
        t = t.drop_back(2);
      auto [rc, idx] = parseRegName(t);
      if (rc == RegClass::GPR)
        takenGPR.insert(idx);
      else if (rc == RegClass::FPR)
        takenFPR.insert(idx);
      else if (rc == RegClass::VR)
        takenVR.insert(idx);
      tok.clear();
    };
    for (char c : tmpl) {
      if (isalnum((unsigned char)c) || c == '_' || c == '.')
        tok += c;
      else
        flush();
    }
    flush();
  }

  // clobbers, and operands pinned to a register, take their registers
  // before we choose any
  for (unsigned i = 0, opNum = 0; i < constraints.size(); ++i) {
    auto &c = constraints[i];
    bool isOp = c.Type != InlineAsm::isClobber && c.Type != InlineAsm::isLabel;
    unsigned thisOp = isOp ? opNum++ : ~0U;
    if (c.Codes.size() != 1)
      continue;
    StringRef code = c.Codes[0];
    if (!(code.starts_with("{") && code.ends_with("}")))
      continue;
    StringRef name = code.drop_front().drop_back();
    auto [rc, idx] = parseRegName(name);
    if (c.Type == InlineAsm::isClobber) {
      if (rc == RegClass::None) {
        // memory, and control and status state that we don't check
        static const set<string> ignored = {
            "memory", "dirflag", "fpsr", "flags", "cc",    "vl",
            "vtype",  "vxrm",    "vxsat", "fflags", "frm", "fcsr"};
        if (!ignored.count(name.lower()))
          asmError("unsupported clobber '" + name.str() + "'");
        continue;
      }
      if (rc == RegClass::GPR) {
        if (idx == 2 || idx == 3 || idx == 4)
          asmError("clobbering sp, gp, or tp is not supported");
        if (idx != 0)
          plan.writableGPR.insert(idx);
        takenGPR.insert(idx);
      } else if (rc == RegClass::FPR) {
        plan.writableFPR.insert(idx);
        takenFPR.insert(idx);
      } else {
        plan.writableVR.insert(idx);
        takenVR.insert(idx);
      }
    } else if (rc == RegClass::GPR) {
      takenGPR.insert(idx);
    } else if (rc == RegClass::FPR) {
      takenFPR.insert(idx);
    } else if (rc == RegClass::VR) {
      // a pinned group occupies as many registers as its type needs
      unsigned n = std::max(1u, vectorRegs(opTypes[thisOp]));
      for (unsigned r = idx; r < idx + n && r < 32; ++r)
        takenVR.insert(r);
    }
  }

  // compressed means one of the eight registers, x8-x15 or f8-f15, that
  // compressed instructions can encode (the cr and cf constraints)
  auto pick = [&](RegClass rc, bool compressed) -> unsigned {
    auto ok = [&](unsigned r) { return !compressed || (r >= 8 && r <= 15); };
    if (rc == RegClass::GPR) {
      for (auto r : gprPool)
        if (ok(r) && takenGPR.insert(r).second)
          return r;
    } else {
      for (auto r : fprPool)
        if (ok(r) && takenFPR.insert(r).second)
          return r;
    }
    asmError("ran out of registers for operands");
  };

  // a group of n vector registers, starting at a multiple of n. v0 is
  // left for masks, and the search starts at v8 so that small programs
  // look like the ones llc writes
  auto pickVR = [&](unsigned n) -> unsigned {
    for (unsigned k = 0; k < 32; k += n) {
      unsigned first = (8 + k) % 32;
      if (first == 0)
        continue;
      bool free = true;
      for (unsigned r = first; r < first + n; ++r)
        free &= !takenVR.count(r);
      if (!free)
        continue;
      for (unsigned r = first; r < first + n; ++r)
        takenVR.insert(r);
      return first;
    }
    asmError("ran out of vector registers for operands");
  };

  auto *retTy = CI.getType();
  auto *retStruct = dyn_cast<StructType>(retTy);
  unsigned nextArg = 0, nextRet = 0;
  // registers holding inputs, which must not be shared, unless tied
  set<pair<AsmOperand::Kind, unsigned>> inputRegs;
  // registers holding direct outputs, which must not be shared either
  set<pair<AsmOperand::Kind, unsigned>> outputRegs;

  for (auto &c : constraints) {
    if (c.Type == InlineAsm::isClobber)
      continue;
    if (c.Type == InlineAsm::isLabel)
      asmError("asm goto is not supported");
    if (c.isMultipleAlternative)
      asmError("multiple alternative constraints are not supported");

    AsmOperand op;
    op.isOutput = c.Type == InlineAsm::isOutput;
    if (op.isOutput && !c.isIndirect) {
      op.retIdx = nextRet++;
      op.ty = retStruct ? retStruct->getElementType(op.retIdx) : retTy;
    } else {
      op.argIdx = nextArg++;
      op.ty = CI.getArgOperand(op.argIdx)->getType();
    }
    unsigned opNum = plan.ops.size();

    // choose the first code we understand. any choice is as good as any
    // other, for a well-formed asm
    bool found = false, tied = false, compressed = false;
    for (auto &codeStr : c.Codes) {
      StringRef code = codeStr;
      if (code == "r" || code == "cr") {
        op.kind = AsmOperand::GPR;
        op.reg = ~0U;
        compressed = code == "cr";
      } else if (code == "f" || code == "cf") {
        op.kind = AsmOperand::FPR;
        op.reg = ~0U;
        compressed = code == "cf";
      } else if (code == "vr" || code == "vd" || code == "vm") {
        // vr is any group; vd excludes v0, which we never hand out
        // anyway; vm is v0, and holds a mask
        op.kind = AsmOperand::VR;
        op.reg = code == "vm" ? 0 : ~0U;
      } else if (code == "m" || code == "o" || code == "A") {
        // RISC-V selects all three the same way, as a base register and
        // an offset of zero
        op.kind = AsmOperand::Mem;
        op.reg = ~0U;
      } else if (code == "i" || code == "n" || code == "I" || code == "J" ||
                 code == "K") {
        if (op.isOutput)
          asmError("an immediate can't be an output");
        auto *ci = dyn_cast<ConstantInt>(CI.getArgOperand(op.argIdx));
        if (!ci)
          asmError("immediate operand " + to_string(opNum) +
                   " is not a constant");
        op.kind = AsmOperand::Imm;
        op.imm = ci->getSExtValue();
        if ((code == "I" && !isInt<12>(op.imm)) ||
            (code == "J" && op.imm != 0) ||
            (code == "K" && !isUInt<5>(ci->getZExtValue())))
          asmError("immediate operand " + to_string(opNum) +
                   " is out of range for its constraint");
      } else if (code.starts_with("{") && code.ends_with("}")) {
        auto [rc, idx] = parseRegName(code.drop_front().drop_back());
        if (rc == RegClass::GPR)
          op.kind = AsmOperand::GPR;
        else if (rc == RegClass::FPR)
          op.kind = AsmOperand::FPR;
        else if (rc == RegClass::VR)
          op.kind = AsmOperand::VR;
        else
          asmError("unsupported register constraint '" + code.str() + "'");
        if (rc == RegClass::GPR && (idx == 0 || idx == 2 || idx == 3 || idx == 4))
          asmError("operands in zero, sp, gp, or tp are not supported");
        op.reg = idx;
      } else if (!code.empty() && isdigit((unsigned char)code[0])) {
        unsigned tiedTo;
        if (op.isOutput || code.getAsInteger(10, tiedTo) || tiedTo >= opNum)
          asmError("bad tied operand constraint '" + code.str() + "'");
        auto &o = plan.ops[tiedTo];
        if (o.kind != AsmOperand::GPR && o.kind != AsmOperand::FPR &&
            o.kind != AsmOperand::VR)
          asmError("only register operands can be tied");
        if (o.ty != op.ty)
          asmError("tied operands of different types are not supported");
        op.kind = o.kind;
        op.reg = o.reg;
        op.nregs = o.nregs;
        // tied operands share a register by design
        tied = true;
      } else {
        continue;
      }
      found = true;
      break;
    }
    if (!found)
      asmError("unsupported constraint for operand " + to_string(opNum));

    // vet the operand's type, and its use of memory
    if (op.kind == AsmOperand::Mem) {
      if (!c.isIndirect)
        asmError("memory operand " + to_string(opNum) + " is not indirect");
    } else if (c.isIndirect) {
      asmError("indirect register operands are not supported");
    }
    if (op.kind == AsmOperand::GPR && !isGPRType(op.ty))
      asmError("operand " + to_string(opNum) +
               " has a type that can't go in a GPR");
    if (op.kind == AsmOperand::FPR && !isFPRType(op.ty))
      asmError("operand " + to_string(opNum) +
               " has a type that can't go in an FPR");

    if (op.kind == AsmOperand::VR && !tied) {
      op.nregs = vectorRegs(op.ty);
      if (!op.nregs)
        asmError("operand " + to_string(opNum) +
                 " has a type that can't go in a vector register group");
      if (op.reg != ~0U && op.reg % op.nregs)
        asmError("vector operand " + to_string(opNum) +
                 " is pinned to a misaligned register group");
      if (op.reg == ~0U)
        op.reg = pickVR(op.nregs);
    }

    if (op.reg == ~0U)
      op.reg = pick(op.kind == AsmOperand::FPR ? RegClass::FPR
                                               : RegClass::GPR,
                    compressed);

    if (op.kind == AsmOperand::VR) {
      if (op.isOutput) {
        if (!outputRegs.insert({op.kind, op.reg}).second)
          asmError("two outputs share a register");
        for (unsigned r = op.reg; r < op.reg + op.nregs; ++r)
          plan.writableVR.insert(r);
      } else if (!tied && !inputRegs.insert({op.kind, op.reg}).second) {
        asmError("two inputs share a register");
      }
    } else if (op.kind == AsmOperand::GPR || op.kind == AsmOperand::FPR) {
      if (op.isOutput) {
        if (!outputRegs.insert({op.kind, op.reg}).second)
          asmError("two outputs share a register");
        if (op.kind == AsmOperand::GPR)
          plan.writableGPR.insert(op.reg);
        else
          plan.writableFPR.insert(op.reg);
      } else if (!tied && !inputRegs.insert({op.kind, op.reg}).second) {
        asmError("two inputs share a register");
      }
    }
    plan.ops.push_back(op);
  }

  // expand the template, following EmitInlineAsmStr() in LLVM's
  // AsmPrinterInlineAsm.cpp and RISCVAsmPrinter's operand printing
  static unsigned uid = 0;
  ++uid;
  auto printOperand = [&](const AsmOperand &op, char mod) -> string {
    switch (op.kind) {
    case AsmOperand::GPR:
    case AsmOperand::FPR: {
      const char *name =
          op.kind == AsmOperand::GPR ? gprNames[op.reg] : fprNames[op.reg];
      if (mod == 0 || mod == 'z')
        return name;
      if (mod == 'i')
        return "";
      if (mod == 'N')
        return to_string(op.reg);
      break;
    }
    case AsmOperand::VR:
      if (mod == 0)
        return "v" + to_string(op.reg);
      break;
    case AsmOperand::Imm:
      if (mod == 0 || mod == 'c')
        return to_string(op.imm);
      if (mod == 'z')
        return op.imm == 0 ? "zero" : to_string(op.imm);
      if (mod == 'i')
        return "i";
      if (mod == 'n')
        return to_string(-op.imm);
      break;
    case AsmOperand::Mem:
      if (mod == 0)
        return string("0(") + gprNames[op.reg] + ")";
      break;
    }
    asmError(string("unsupported operand modifier '") + mod + "'");
  };

  string text;
  int curVariant = -1;
  auto inVariant = [&]() { return curVariant == -1 || curVariant == 0; };
  for (size_t i = 0; i < tmpl.size();) {
    char ch = tmpl[i];
    if (ch != '$') {
      if (inVariant())
        text += ch;
      ++i;
      continue;
    }
    if (++i == tmpl.size())
      asmError("template ends with '$'");
    ch = tmpl[i];
    if (ch == '$') {
      if (inVariant())
        text += '$';
      ++i;
      continue;
    }
    if (ch == '(') {
      if (curVariant != -1)
        asmError("nested variants in template");
      curVariant = 0;
      ++i;
      continue;
    }
    if (ch == '|') {
      if (curVariant == -1)
        text += '|';
      else
        ++curVariant;
      ++i;
      continue;
    }
    if (ch == ')') {
      if (curVariant == -1)
        text += '}';
      else
        curVariant = -1;
      ++i;
      continue;
    }
    bool braces = ch == '{';
    if (braces)
      ++i;
    if (braces && i < tmpl.size() && tmpl[i] == ':') {
      auto end = tmpl.find('}', i);
      if (end == StringRef::npos)
        asmError("unterminated ${:...} in template");
      auto special = tmpl.slice(i + 1, end);
      if (inVariant()) {
        if (special == "uid")
          text += to_string(uid);
        else if (special == "comment")
          text += '#';
        else
          asmError("unsupported ${:" + special.str() + "} in template");
      }
      i = end + 1;
      continue;
    }
    size_t start = i;
    while (i < tmpl.size() && isdigit((unsigned char)tmpl[i]))
      ++i;
    unsigned val;
    if (tmpl.slice(start, i).getAsInteger(10, val) || val >= plan.ops.size())
      asmError("bad operand reference in template");
    char mod = 0;
    if (braces) {
      if (i < tmpl.size() && tmpl[i] == ':') {
        if (i + 1 >= tmpl.size())
          asmError("bad operand modifier in template");
        mod = tmpl[i + 1];
        i += 2;
      }
      if (i >= tmpl.size() || tmpl[i] != '}')
        asmError("bad ${...} in template");
      ++i;
    }
    if (inVariant())
      text += printOperand(plan.ops[val], mod);
  }

  // the labels give the lifter an entry block and an exit block; the exit
  // block is where control leaves the asm
  plan.text = "\t.text\n.Lasm_entry:\n" + text + "\n.Lasm_exit:\n";
  return plan;
}

Function *riscv2llvm::liftInlineAsm(const AsmPlan &plan, FunctionType *fTy) {
  inlineAsmMode = true;
  asmPlan = &plan;

  parseAssembly();

  auto &MBBs = Str->MF.BBs;
  if (MBBs.empty() || MBBs.back().getName() != ".Lasm_exit")
    asmError("the asm must end in its code section");
  // every branch has to land inside the asm block
  for (auto &mbb : MBBs) {
    for (auto &inst : mbb.getInstrs()) {
      if (!IA->isBranch(inst))
        continue;
      for (auto &op : inst) {
        if (!op.isExpr())
          continue;
        auto *sre = dyn_cast<MCSymbolRefExpr>(op.getExpr());
        if (sre && !Str->MF.findBlockByName(sre->getSymbol().getName().str()))
          asmError("a branch to a label outside the asm block is not "
                   "supported");
      }
    }
  }

  assertDecl = Function::Create(
      FunctionType::get(Type::getVoidTy(Ctx), {getIntTy(1)}, false),
      Function::ExternalLinkage, "llvm.assert", LiftedModule);
  liftedFn = Function::Create(fTy, GlobalValue::ExternalLinkage,
                              "__backend_tv_inline_asm", LiftedModule);

  auto BBs = createBlocks();
  LLVMBB = BBs[0].first;

  // the asm may push and pop: give it a stack of its own, rather than
  // leaving sp pointing nowhere. finishInlineAsm() checks that sp is back
  // where it started
  stackBytes = fallbackStackBytes;
  createStackMem();

  createRegisterFile();

  createStore(createGEP(getIntTy(8), stackMem,
                        {getUnsignedIntConst(stackBytes, 64)}, ""),
              RegFile[RISCV::X2]);

  // place the inputs, and the addresses of memory operands
  auto i64ty = getIntTy(64);
  for (auto &op : plan.ops) {
    if (op.argIdx < 0 || op.kind == AsmOperand::Imm)
      continue;
    Value *arg = liftedFn->getArg(op.argIdx);
    if (op.kind == AsmOperand::VR) {
      // as a caller would leave a vector argument: in the low bits of its
      // group, with the rest of the group unknown
      writeVectorArg(arg, vectorGroupLoc(op));
      continue;
    }
    if (op.kind == AsmOperand::FPR) {
      updateFPReg(arg, RISCV::F0_Q + op.reg);
      continue;
    }
    // inline asm inputs are any-extended: bits above the value are unknown
    if (arg->getType()->isIntegerTy())
      arg = enforceSExtZExt(arg, false, false);
    createStore(arg, lookupReg(RISCV::X0 + op.reg));
  }

  for (unsigned i = 0; i < 32; ++i) {
    asmEntryGPR[i] = readFromReg(RISCV::X0 + i, i64ty);
    asmEntryFPR[i] = createLoad(i64ty, lookupFPReg(RISCV::F0_Q + i));
    asmEntryVR[i] = createLoad(getIntTy(VLEN), lookupVReg(i));
  }

  set<BasicBlock *> fallthroughBlocks;
  for (unsigned i = 0; i + 1 < BBs.size(); ++i)
    liftBlock(BBs[i].first, BBs[i].second, fallthroughBlocks);
  if (!fallthroughBlocks.empty())
    asmError("control can leave the asm block other than at its end");

  LLVMBB = BBs.back().first;
  finishInlineAsm(plan);

  string err;
  raw_string_ostream ss(err);
  if (verifyModule(*LiftedModule, &ss)) {
    *out << err << "\n\n";
    asmError("lifted asm is broken, this should not happen");
  }
  return liftedFn;
}

// the exit block: check the asm's contract and return its outputs
void riscv2llvm::finishInlineAsm(const AsmPlan &plan) {
  auto i64ty = getIntTy(64);
  for (unsigned i = 1; i < 32; ++i)
    if (!plan.writableGPR.count(i))
      assertSame(asmEntryGPR[i], readFromReg(RISCV::X0 + i, i64ty));
  // only the low 64 bits of an FPR are architectural
  for (unsigned i = 0; i < 32; ++i)
    if (!plan.writableFPR.count(i))
      assertSame(asmEntryFPR[i],
                 createLoad(i64ty, lookupFPReg(RISCV::F0_Q + i)));
  for (unsigned i = 0; i < 32; ++i)
    if (!plan.writableVR.count(i))
      assertSame(asmEntryVR[i], createLoad(getIntTy(VLEN), lookupVReg(i)));

  vector<Value *> results;
  for (auto &op : plan.ops) {
    if (op.retIdx < 0)
      continue;
    Value *v;
    if (op.kind == AsmOperand::VR) {
      v = readVectorRet(cast<VectorType>(op.ty), vectorGroupLoc(op));
    } else if (op.kind == AsmOperand::FPR) {
      // on RISC-V, a value narrower than FLEN is held NaN-boxed, and llc
      // relies on that: it may move a half or float result with a wider
      // instruction, or return it as is. so an asm that leaves a narrow
      // result improperly boxed hasn't produced a value of that type,
      // which makes the source UB. FLEN is 64; the backing register's
      // upper 64 bits aren't architectural
      auto width = getBitWidth(op.ty);
      if (width < 64) {
        auto bits = createLoad(i64ty, lookupFPReg(RISCV::F0_Q + op.reg));
        auto mask = ConstantInt::get(Ctx, APInt::getHighBitsSet(64, 64 - width));
        assertSame(createAnd(bits, mask), mask);
      }
      v = readFromFPReg(RISCV::F0_Q + op.reg, op.ty);
    } else if (op.ty->isPointerTy()) {
      v = readFromReg(RISCV::X0 + op.reg, op.ty);
    } else {
      v = createTrunc(readFromReg(RISCV::X0 + op.reg, i64ty), op.ty);
    }
    assert((unsigned)op.retIdx == results.size());
    results.push_back(v);
  }

  auto *retTy = liftedFn->getReturnType();
  if (retTy->isVoidTy()) {
    createReturn(nullptr);
  } else if (retTy->isStructTy()) {
    Value *agg = PoisonValue::get(retTy);
    for (unsigned i = 0; i < results.size(); ++i)
      agg = InsertValueInst::Create(agg, results[i], {i}, nextName(), LLVMBB);
    createReturn(agg);
  } else {
    assert(results.size() == 1);
    createReturn(results[0]);
  }
}

// copy the helper into the source module, pointing its references to
// globals at the source module's own
Function *riscv2llvm::moveHelperToModule(Function *helper, Module *dest) {
  ValueToValueMapTy VMap;
  auto *src = helper->getParent();
  for (auto &f : *src) {
    if (&f == helper || f.use_empty())
      continue;
    auto *d = dest->getFunction(f.getName());
    if (!d) {
      d = Function::Create(f.getFunctionType(), GlobalValue::ExternalLinkage,
                           f.getName(), dest);
      d->copyAttributesFrom(&f);
    } else if (d->getFunctionType() != f.getFunctionType()) {
      asmError("lifted asm declares '" + f.getName().str() +
               "' with the wrong type");
    }
    VMap[&f] = d;
  }
  for (auto &g : src->globals()) {
    auto *d = dest->getNamedGlobal(g.getName());
    if (!d)
      asmError("lifted asm refers to global '" + g.getName().str() +
               "', which the source doesn't have");
    if (d->getValueType() != g.getValueType())
      asmError("lifted asm declares '" + g.getName().str() +
               "' with the wrong type");
    VMap[&g] = d;
  }

  auto *NF = Function::Create(helper->getFunctionType(),
                              GlobalValue::InternalLinkage,
                              "__backend_tv_inline_asm", dest);
  auto destArg = NF->arg_begin();
  for (auto &a : helper->args())
    VMap[&a] = &*destArg++;
  SmallVector<ReturnInst *, 4> returns;
  CloneFunctionInto(NF, helper, VMap,
                    CloneFunctionChangeType::DifferentModule, returns);
  return NF;
}

void riscv2llvm::rewriteInlineAsm(Function *fn) {
  vector<CallBase *> asms;
  for (auto &bb : *fn)
    for (auto &i : bb)
      if (auto *cb = dyn_cast<CallBase>(&i); cb && cb->isInlineAsm())
        asms.push_back(cb);

  for (auto *cb : asms) {
    auto *ci = dyn_cast<CallInst>(cb);
    if (!ci)
      asmError("asm goto is not supported");

    auto plan = planInlineAsm(*ci);
    debug() << "\nlifting source-side inline asm, expanded as:\n"
            << plan.text << "\n";

    std::unordered_map<unsigned, Instruction *> noLines;
    riscv2llvm sub(fn, MemoryBuffer::getMemBufferCopy(plan.text, "inline asm"),
                   noLines, out, Targ, DefaultTT, DefaultCPU, DefaultFeatures);
    auto *helper = sub.liftInlineAsm(plan, ci->getFunctionType());

    debug() << "lifted inline asm:\n" << moduleToString(sub.LiftedModule);
    auto err = llvm_util::optimize_module(*sub.LiftedModule, optimizeTgt);
    if (!err.empty())
      asmError("optimizing lifted asm failed: " + err);
    sub.fixupOptimizedTgt(helper);
    // the contract checks that optimization proved are noise in the source
    for (auto &bb : *helper)
      for (auto &i : make_early_inc_range(bb))
        if (auto *call = dyn_cast<CallInst>(&i);
            call && call->getCalledFunction() == sub.assertDecl &&
            isa<ConstantInt>(call->getArgOperand(0)) &&
            cast<ConstantInt>(call->getArgOperand(0))->isOne())
          call->eraseFromParent();
    debug() << "optimized lifted inline asm:\n"
            << moduleToString(sub.LiftedModule);

    auto *moved = moveHelperToModule(helper, fn->getParent());
    // the asm call's attributes (elementtype, memory effects) describe the
    // asm, not the helper
    ci->setAttributes(AttributeList());
    ci->setCalledOperand(moved);
    InlineFunctionInfo IFI;
    auto res = InlineFunction(*ci, IFI);
    if (!res.isSuccess())
      asmError(string("inlining lifted asm failed: ") +
               res.getFailureReason());
    moved->eraseFromParent();
  }
}
