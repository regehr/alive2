/*
 * source-side inline asm, the ISA-neutral parts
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
 *    text, just as the backend's AsmPrinter would have printed it with our
 *    choices
 *
 * 2. a fresh lifter instance, in inline asm mode, lifts that text into a
 *    helper function whose type is the asm's own type. the helper places
 *    the inputs in their registers -- leaving every other register holding
 *    an unknown value, except the stack pointer, which points to the top of
 *    a scratch stack of its own -- runs the lifted instructions, and
 *    collects the outputs. before collecting them, it asserts that every
 *    register the asm doesn't declare as an output or clobber still holds
 *    its original value. an asm that breaks this contract makes the source
 *    UB
 *
 * 3. the helper is optimized like lifted target code, moved into the
 *    source module, and inlined in place of the asm call
 *
 * each backend supplies hooks (see mc2llvm.h) for what differs between
 * ISAs: register names and classes, constraint codes, operand printing,
 * and how values move between operands and registers.
 *
 * known limitations: the source always gives operands distinct registers,
 * so an asm that writes a non-earlyclobber output before it has read all
 * of its inputs -- which llc may legally put in the same register -- can
 * produce a false alarm. so can an asm that accesses memory it doesn't
 * declare, since llc may reorder memory accesses around it. the asm may
 * use scratch memory at statically known offsets below the entry stack
 * pointer. unknown offsets, accesses to the caller's frame, and escaping
 * scratch addresses are rejected. a symbol operand must name a global with no
 * offset; it resolves to the source module's own global. asm goto is
 * supported: a branch to one of its labels leaves the asm there, and the
 * callbr becomes a switch on the exit the helper took. other control flow
 * out of the asm block (calls, returns, branches elsewhere) is rejected.
 */

#include "backend_tv/mc2llvm.h"
#include "llvm_util/llvm_optimizer.h"

#include "llvm/Analysis/AssumptionCache.h"
#include "llvm/Analysis/LoopInfo.h"
#include "llvm/Analysis/ScalarEvolutionExpressions.h"
#include "llvm/Analysis/TargetLibraryInfo.h"
#include "llvm/IR/ConstantRange.h"
#include "llvm/IR/Dominators.h"
#include "llvm/IR/InlineAsm.h"
#include "llvm/IR/Instructions.h"
#include "llvm/Support/MemoryBuffer.h"
#include "llvm/Transforms/Utils/Cloning.h"
#include "llvm/Transforms/Utils/ValueMapper.h"

#include <cctype>
#include <set>
#include <string>
#include <vector>

using namespace std;
using namespace lifter;
using namespace llvm;

namespace {

// SCEV deliberately leaves ptrtoint/inttoptr opaque. For scratch sizing
// we only need address bits, on our integral 64-bit targets. Interpret
// those casts in the analysis without changing the lifted IR's provenance.
class AsmStackAddresses : public SCEVRewriteVisitor<AsmStackAddresses> {
  SmallPtrSet<const SCEV *, 16> active;

public:
  using SCEVRewriteVisitor::SCEVRewriteVisitor;

  SCEVUse visit(SCEVUse s) {
    if (!active.insert(s).second)
      return s;
    auto result = SCEVRewriteVisitor::visit(s);
    active.erase(s);
    return result;
  }

  SCEVUse visitUnknown(SCEVUseT<const SCEVUnknown *> s) {
    if (auto *cast = dyn_cast<PtrToIntInst>(s->getValue());
        cast && cast->getType()->isIntegerTy(64))
      return visit(SE.getPtrToAddrExpr(SE.getSCEV(cast->getOperand(0))));
    return s;
  }

  SCEVUse visitPtrToAddrExpr(SCEVUseT<const SCEVPtrToAddrExpr *> s) {
    if (auto *unknown = dyn_cast<SCEVUnknown>(s->getOperand()))
      if (auto *cast = dyn_cast<IntToPtrInst>(unknown->getValue());
          cast && cast->getOperand(0)->getType()->isIntegerTy(64))
        return visit(SE.getSCEV(cast->getOperand(0)));
    return SCEVRewriteVisitor::visitPtrToAddrExpr(s);
  }
};

} // namespace

void mc2llvm::asmError(const string &msg) {
  *out << "\nERROR: inline asm: " << msg << "\n\n";
  out->flush();
  exit(-1);
}

mc2llvm::AsmPlan mc2llvm::planInlineAsm(CallBase &CI) {
  auto *IAsm = cast<InlineAsm>(CI.getCalledOperand());
  if (IAsm->getDialect() != InlineAsm::AD_ATT)
    asmError("only the default dialect is supported");
  if (IAsm->canThrow())
    asmError("unwinding asm is not supported");

  StringRef tmpl = IAsm->getAsmString();
  auto constraints = IAsm->ParseConstraints();

  AsmPlan plan;
  plan.asmRetTy = CI.getType();
  // registers we can't hand out to an operand
  set<AsmReg> taken;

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

  // registers the asm text names for itself: we must not pick one of
  // those, or the asm would see our operand where it expects its own
  // register. this is conservative: any word that happens to spell a
  // register counts
  {
    string tok;
    auto flush = [&]() {
      if (auto r = parseAsmRegName(tok))
        taken.insert(*r);
      tok.clear();
    };
    for (char c : tmpl) {
      if (isalnum((unsigned char)c) || c == '_')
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
    auto r = parseAsmRegName(name);
    if (c.Type == InlineAsm::isClobber) {
      if (!r) {
        // memory, and control and status state that we don't check
        if (!isIgnoredAsmClobber(name.lower()))
          asmError("unsupported clobber '" + name.str() + "'");
        continue;
      }
      if (vetAsmFixedReg(*r, true))
        plan.writable.insert(*r);
      taken.insert(*r);
    } else if (r) {
      // a pinned group occupies as many registers as its type needs
      unsigned n = std::max(1u, asmGroupSize(r->first, opTypes[thisOp]));
      for (unsigned k = 0; k < n; ++k)
        taken.insert({r->first, r->second + k});
    }
  }

  // a group of n registers of class rc, starting at a multiple of n, in
  // [lo, hi]
  auto pick = [&](unsigned rc, unsigned n, unsigned lo,
                  unsigned hi) -> unsigned {
    for (auto first : asmRegPool(rc)) {
      if (first % n || first < lo || first + n - 1 > hi)
        continue;
      bool free = true;
      for (unsigned k = 0; k < n; ++k)
        free &= !taken.count({rc, first + k});
      if (!free)
        continue;
      for (unsigned k = 0; k < n; ++k)
        taken.insert({rc, first + k});
      return first;
    }
    asmError("ran out of registers for operands");
  };

  auto *retTy = CI.getType();
  auto *retStruct = dyn_cast<StructType>(retTy);
  unsigned nextArg = 0, nextRet = 0;
  // registers holding inputs, which must not be shared, unless tied
  set<AsmReg> inputRegs;
  // registers holding direct outputs, which must not be shared either
  set<AsmReg> outputRegs;

  for (auto &c : constraints) {
    if (c.Type == InlineAsm::isClobber)
      continue;
    if (c.Type == InlineAsm::isLabel) {
      // asm goto's labels; see AsmPlan::numLabels
      AsmOperand op;
      op.kind = AsmOperand::Label;
      op.label = plan.numLabels++;
      plan.ops.push_back(op);
      continue;
    }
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

    // the operand's value as an immediate (an integer constant) or a
    // symbol (a global, possibly behind casts). on success, fill in op;
    // otherwise return why not
    auto asImm = [&](StringRef code, AsmOperand &o) -> string {
      if (o.isOutput)
        return "an immediate can't be an output";
      auto *ci = dyn_cast<ConstantInt>(CI.getArgOperand(o.argIdx));
      if (!ci)
        return "immediate operand " + to_string(opNum) + " is not a constant";
      auto imm = ci->getBitWidth() <= 64 ? asmImmediate(code, ci) : nullopt;
      if (!imm)
        return "immediate operand " + to_string(opNum) +
               " is out of range for its constraint";
      o.kind = AsmOperand::Imm;
      o.imm = *imm;
      return "";
    };
    auto asSym = [&](AsmOperand &o) -> string {
      if (o.isOutput)
        return "a symbol can't be an output";
      auto *v = CI.getArgOperand(o.argIdx);
      if (!v->getType()->isPointerTy())
        return "symbol operand " + to_string(opNum) + " is not a pointer";
      APInt offset(DL.getIndexTypeSizeInBits(v->getType()), 0);
      auto *gv = dyn_cast<GlobalValue>(
          v->stripAndAccumulateConstantOffsets(DL, offset, true));
      if (!gv)
        return "symbol operand " + to_string(opNum) +
               " is not a function or global variable";
      // the lifters only partly handle symbol+offset expressions
      if (!offset.isZero())
        return "symbol operand " + to_string(opNum) +
               " has an offset, which is not supported";
      // nameGlobals() names every global and function, and aliases are
      // rejected before we get here
      assert(gv->hasName());
      o.kind = AsmOperand::Sym;
      o.sym = gv->getName().str();
      return "";
    };

    // choose the first code we understand, and that the operand fits. any
    // choice is as good as any other, for a well-formed asm
    bool found = false, tied = false;
    string whyNot;
    for (auto &codeStr : c.Codes) {
      StringRef code = codeStr;
      AsmOperand cand = op;
      string err;
      if (classifyAsmConstraint(code, cand)) {
        if (cand.kind == AsmOperand::Imm)
          err = asImm(code, cand);
        else if (cand.kind == AsmOperand::Sym)
          err = asSym(cand);
      } else if (code == "m" || code == "o") {
        // o, an offsettable address, is selected like m on the targets we
        // support: a base register and an offset of zero
        cand.kind = AsmOperand::Mem;
        cand.rc = 0;
        cand.reg = ~0U;
      } else if (code == "n") {
        err = asImm(code, cand);
      } else if (code == "s") {
        err = asSym(cand);
      } else if (code == "i" || code == "X") {
        // a constant or a symbol. X is any operand at all, but here only
        // those two kinds, since we can't tell what else the asm expects
        err = asImm(code, cand);
        if (!err.empty() && asSym(cand).empty())
          err = "";
      } else if (code.starts_with("{") && code.ends_with("}")) {
        auto r = parseAsmRegName(code.drop_front().drop_back());
        if (!r)
          asmError("unsupported register constraint '" + code.str() + "'");
        vetAsmFixedReg(*r, false);
        cand.kind = AsmOperand::Reg;
        cand.rc = r->first;
        cand.reg = r->second;
      } else if (!code.empty() && isdigit((unsigned char)code[0])) {
        // the IR parser only accepts a digit constraint on an input, tied
        // to an earlier output
        unsigned tiedTo;
        bool badTie [[maybe_unused]] = cand.isOutput ||
                                       code.getAsInteger(10, tiedTo) ||
                                       tiedTo >= opNum ||
                                       !plan.ops[tiedTo].isOutput;
        assert(!badTie);
        auto &o = plan.ops[tiedTo];
        if (o.kind != AsmOperand::Reg)
          asmError("only register operands can be tied");
        if (o.ty != cand.ty)
          asmError("tied operands of different types are not supported");
        cand.kind = o.kind;
        cand.rc = o.rc;
        cand.reg = o.reg;
        cand.nregs = o.nregs;
        // tied operands share a register by design
        tied = true;
      } else {
        continue;
      }
      if (!err.empty()) {
        whyNot = err;
        continue;
      }
      op = cand;
      op.code = code.str();
      found = true;
      break;
    }
    if (!found && !whyNot.empty())
      asmError(whyNot);
    if (!found)
      asmError("unsupported constraint for operand " + to_string(opNum));

    // vet the operand's type, and its use of memory
    if (op.kind == AsmOperand::Mem) {
      if (!c.isIndirect)
        asmError("memory operand " + to_string(opNum) + " is not indirect");
    } else if (c.isIndirect) {
      asmError("indirect register operands are not supported");
    }
    if (op.kind == AsmOperand::CondCode && !op.isOutput)
      asmError("a condition code operand must be an output");

    if (op.kind == AsmOperand::Reg && !tied) {
      op.nregs = asmGroupSize(op.rc, op.ty);
      if (!op.nregs)
        asmError("operand " + to_string(opNum) +
                 " has a type that can't go in its kind of register");
      if (op.reg != ~0U && op.reg % op.nregs)
        asmError("operand " + to_string(opNum) +
                 " is pinned to a misaligned register group");
      if (op.reg == ~0U)
        op.reg = pick(op.rc, op.nregs, op.regLo, op.regHi);
    }
    if (op.kind == AsmOperand::Mem && op.reg == ~0U)
      op.reg = pick(0, 1, 0, ~0U);

    if (op.kind == AsmOperand::Reg) {
      if (op.isOutput) {
        if (!outputRegs.insert({op.rc, op.reg}).second)
          asmError("two outputs share a register");
        for (unsigned k = 0; k < op.nregs; ++k)
          plan.writable.insert({op.rc, op.reg + k});
      } else if (!tied && !inputRegs.insert({op.rc, op.reg}).second) {
        asmError("two inputs share a register");
      }
    }
    plan.ops.push_back(op);
  }

  // expand the template, following EmitInlineAsmStr() in LLVM's
  // AsmPrinterInlineAsm.cpp; the backend prints the operands
  static unsigned uid = 0;
  ++uid;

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
          text += MAI->getCommentString();
        else if (special == "private")
          text += DL.getInternalSymbolPrefix();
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
    if (inVariant()) {
      auto &op = plan.ops[val];
      // a label prints as its block's symbol, whatever the modifier, as in
      // EmitInlineAsmStr()
      if (op.kind == AsmOperand::Label) {
        text += ".Lasm_goto_" + to_string(op.label);
        continue;
      }
      if (op.kind == AsmOperand::CondCode)
        asmError("a condition code operand can't appear in the template");
      // the generic modifiers, which AsmPrinter::PrintAsmOperand handles
      // before asking the backend
      if (op.kind == AsmOperand::Imm && (mod == 'c' || mod == 'a'))
        text += to_string(op.imm);
      else if (op.kind == AsmOperand::Imm && mod == 'n')
        text += to_string(-op.imm);
      else if (op.kind == AsmOperand::Imm && mod == 's')
        text += to_string((32 - op.imm) & 31);
      else if (op.kind == AsmOperand::Sym && (mod == 0 || mod == 'c' ||
                                             mod == 'a'))
        text += op.sym;
      else
        text += printAsmOperand(op, mod);
    }
  }

  // the labels give the lifter an entry block and the exit blocks, where
  // control leaves the asm: first the fallthrough exit, then one for each
  // of asm goto's labels
  plan.text = "\t.text\n.Lasm_entry:\n" + text + "\n.Lasm_exit:\n";
  for (unsigned k = 0; k < plan.numLabels; ++k)
    plan.text += ".Lasm_goto_" + to_string(k) + ":\n";
  return plan;
}

Function *mc2llvm::liftInlineAsm(const AsmPlan &plan, FunctionType *fTy) {
  inlineAsmMode = true;

  parseAssembly();

  auto &MBBs = Str->MF.BBs;
  unsigned numExits = 1 + plan.numLabels;
  auto exitName = [](unsigned e) {
    return e == 0 ? string(".Lasm_exit") : ".Lasm_goto_" + to_string(e - 1);
  };
  if (MBBs.size() <= numExits)
    asmError("the asm must end in its code section");
  for (unsigned e = 0; e < numExits; ++e)
    if (MBBs[MBBs.size() - numExits + e].getName() != exitName(e))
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
  // leaving the stack pointer pointing nowhere. finishInlineAsm() checks
  // that it's back where it started
  stackBytes = fallbackStackBytes;
  createStackMem();

  createAsmMachineState();

  createStore(createGEP(getIntTy(8), stackMem,
                        {getUnsignedIntConst(stackBytes, 64)}, ""),
              RegFile[stackPointerReg().id()]);

  // place the inputs, and the addresses of memory operands
  for (auto &op : plan.ops)
    if (op.argIdx >= 0 &&
        (op.kind == AsmOperand::Reg || op.kind == AsmOperand::Mem))
      writeAsmInput(op, liftedFn->getArg(op.argIdx));

  asmChecked = asmPreservedRegs();
  for (auto &r : asmChecked)
    r.entry = createLoad(getIntTy(r.width), r.storage);

  set<BasicBlock *> fallthroughBlocks;
  for (unsigned i = 0; i + numExits < BBs.size(); ++i)
    liftBlock(BBs[i].first, BBs[i].second, fallthroughBlocks);
  // the exit blocks aren't lifted here, so no lifted block is the last
  // one, and every block has a successor or was rejected
  assert(fallthroughBlocks.empty());

  for (unsigned e = 0; e < numExits; ++e) {
    LLVMBB = BBs[BBs.size() - numExits + e].first;
    finishInlineAsm(plan, e);
  }

  string err;
  raw_string_ostream ss(err);
  if (verifyModule(*LiftedModule, &ss)) {
    *out << err << "\n\n";
    asmError("lifted asm is broken, this should not happen");
  }
  return liftedFn;
}

// A finite scratch stack is a modeling limit, not source UB. Promote the
// register file, then examine every use of the scratch address BEFORE the
// main optimization pipeline can exploit an out-of-bounds access. SROA
// only promotes our register allocas; the scratch stack is still a call
// to the opaque allocator. Size constant-offset accesses below entry SP,
// and reject addresses that escape or whose offsets we cannot establish.
void mc2llvm::sizeInlineAsmStack() {
  auto err = llvm_util::optimize_module(*LiftedModule, "function(sroa)");
  if (!err.empty())
    asmError("promoting the inline asm register file failed: " + err);

  DominatorTree DT(*liftedFn);
  LoopInfo LI(DT);
  AssumptionCache AC(*liftedFn);
  TargetLibraryInfoImpl TLII(LiftedModule->getTargetTriple());
  TargetLibraryInfo TLI(TLII);
  ScalarEvolution SE(*liftedFn, TLI, AC, DT, LI);
  AsmStackAddresses addresses(SE);
  auto base = SE.getPtrToAddrExpr(SE.getSCEV(stackMem));
  int64_t lowest = 0;
  auto access = [&](Value *ptr, Type *ty) {
    auto addr = addresses.visit(SE.getPtrToAddrExpr(SE.getSCEV(ptr)));
    auto range = SE.getSignedRange(SE.getMinusSCEV(addr, base));
    auto *offset = range.getSingleElement();
    if (!offset || !offset->isSignedIntN(64))
      asmError("cannot determine scratch-stack access bounds");
    int64_t start = offset->getSExtValue();
    auto size = DL.getTypeStoreSize(ty);
    // lifted instructions access fixed-size values of at most 64 bytes
    assert(!size.isScalable() && size.getFixedValue() <= UINT32_MAX);
    if (start > (int64_t)stackBytes - (int64_t)size.getFixedValue())
      asmError("access above the inline asm's entry stack pointer is not "
               "supported");
    // Bound the allocation size and avoid overflow when negating start.
    if (start < -(int64_t)UINT32_MAX)
      asmError("scratch-stack requirement is too large");
    lowest = min(lowest, start);
  };

  SmallPtrSet<Value *, 32> seen;
  SmallVector<Value *, 32> worklist{stackMem};
  while (!worklist.empty()) {
    auto *v = worklist.pop_back_val();
    if (!seen.insert(v).second)
      continue;
    for (auto *user : v->users()) {
      auto *i = cast<Instruction>(user);
      if (auto *load = dyn_cast<LoadInst>(i)) {
        access(load->getPointerOperand(), load->getType());
        // No scratch-derived address may be stored, so a load cannot
        // recover one. Its result is ordinary data.
        continue;
      }
      if (auto *store = dyn_cast<StoreInst>(i)) {
        if (store->getValueOperand() == v)
          asmError("escaping scratch-stack addresses are not supported");
        access(store->getPointerOperand(), store->getValueOperand()->getType());
        continue;
      }
      // Comparing addresses doesn't propagate an address to the result.
      if (isa<ICmpInst>(i))
        continue;
      if (i->isTerminator() || i->mayReadOrWriteMemory() || isa<CallBase>(i))
        asmError("escaping scratch-stack addresses are not supported");
      worklist.push_back(i);
    }
  }

  if (lowest == 0)
    return;
  uint64_t grow = alignTo((uint64_t)-lowest, 16);
  stackBytes += grow;
  stackSize = getUnsignedIntConst(stackBytes + 8 * numStackSlots, 64);
  auto *alloc = cast<CallInst>(stackMem);
  alloc->setArgOperand(0, stackSize);
  // Move all existing addresses up by grow, including entry SP. Leave
  // stackMem itself pointing at the allocation's actual base for fixup.
  auto *shift = GetElementPtrInst::Create(
      getIntTy(8), stackMem, {getUnsignedIntConst(grow, 64)}, "scratch.base",
      alloc->getNextNode()->getIterator());
  stackMem->replaceUsesWithIf(shift, [shift](Use &u) {
    return u.getUser() != shift;
  });
}

// an exit block: check the asm's contract and return its outputs, along
// with which exit this is, for asm goto
void mc2llvm::finishInlineAsm(const AsmPlan &plan, unsigned exit) {
  for (auto &r : asmChecked)
    if (!plan.writable.count(r.reg))
      assertSame(r.entry, createLoad(getIntTy(r.width), r.storage));

  vector<Value *> results;
  for (auto &op : plan.ops) {
    if (op.retIdx < 0)
      continue;
    auto *v = readAsmOutput(op);
    assert(v && v->getType() == op.ty);
    assert((unsigned)op.retIdx == results.size());
    results.push_back(v);
  }

  // the asm's own result
  auto *retTy = plan.asmRetTy;
  Value *result = nullptr;
  if (retTy->isStructTy()) {
    Value *agg = PoisonValue::get(retTy);
    for (unsigned i = 0; i < results.size(); ++i)
      agg = InsertValueInst::Create(agg, results[i], {i}, nextName(), LLVMBB);
    result = agg;
  } else if (!retTy->isVoidTy()) {
    assert(results.size() == 1);
    result = results[0];
  }

  if (plan.numLabels == 0) {
    createReturn(result);
    return;
  }
  auto *idx = getUnsignedIntConst(exit, 32);
  if (!result) {
    createReturn(idx);
    return;
  }
  Value *pair = PoisonValue::get(liftedFn->getReturnType());
  pair = InsertValueInst::Create(pair, result, {0}, nextName(), LLVMBB);
  pair = InsertValueInst::Create(pair, idx, {1}, nextName(), LLVMBB);
  createReturn(pair);
}

// copy the helper into the source module, pointing its references to
// globals at the source module's own
Function *mc2llvm::moveHelperToModule(Function *helper, Module *dest) {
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
    // lookupGlobal() declares only the source module's globals, with
    // their own types
    auto *d = dest->getNamedGlobal(g.getName());
    assert(d && d->getValueType() == g.getValueType());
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

void mc2llvm::rewriteInlineAsm(Function *fn) {
  vector<CallBase *> asms;
  for (auto &bb : *fn)
    for (auto &i : bb)
      if (auto *cb = dyn_cast<CallBase>(&i); cb && cb->isInlineAsm())
        asms.push_back(cb);

  for (auto *cb : asms) {
    auto plan = planInlineAsm(*cb);
    debug() << "\nlifting source-side inline asm, expanded as:\n"
            << plan.text << "\n";

    auto *cbr = dyn_cast<CallBrInst>(cb);
    unsigned numIndirect = cbr ? cbr->getNumIndirectDests() : 0;
    // the IR verifier requires one indirect destination per label
    assert(plan.numLabels == numIndirect);

    // the helper's type: the asm's own, plus the exit it took, for asm goto
    auto *asmTy = cb->getFunctionType();
    auto *helperTy = asmTy;
    if (plan.numLabels) {
      auto *i32 = Type::getInt32Ty(Ctx);
      auto *rTy = asmTy->getReturnType()->isVoidTy()
                      ? (Type *)i32
                      : StructType::get(Ctx, {asmTy->getReturnType(), i32});
      helperTy = FunctionType::get(rTy, asmTy->params(), false);
    }

    std::unordered_map<unsigned, Instruction *> noLines;
    auto sub = createInlineAsmLifter(
        fn, MemoryBuffer::getMemBufferCopy(plan.text, "inline asm"), noLines);
    auto *helper = sub->liftInlineAsm(plan, helperTy);
    sub->sizeInlineAsmStack();
    inlineAsmStackBytes = max(inlineAsmStackBytes, sub->stackBytes);

    debug() << "lifted inline asm:\n" << moduleToString(sub->LiftedModule);
    auto err = llvm_util::optimize_module(*sub->LiftedModule, optimizeTgt);
    if (!err.empty())
      asmError("optimizing lifted asm failed: " + err);
    sub->fixupOptimizedTgt(helper);
    // the contract checks that optimization proved are noise in the source
    for (auto &bb : *helper)
      for (auto &i : make_early_inc_range(bb))
        if (auto *call = dyn_cast<CallInst>(&i);
            call && call->getCalledFunction() == sub->assertDecl &&
            isa<ConstantInt>(call->getArgOperand(0)) &&
            cast<ConstantInt>(call->getArgOperand(0))->isOne())
          call->eraseFromParent();
    debug() << "optimized lifted inline asm:\n"
            << moduleToString(sub->LiftedModule);

    auto *moved = moveHelperToModule(helper, fn->getParent());
    CallInst *ci = dyn_cast<CallInst>(cb);
    if (ci) {
      // the asm call's attributes (elementtype, memory effects) describe
      // the asm, not the helper
      ci->setAttributes(AttributeList());
      ci->setCalledOperand(moved);
    } else {
      // asm goto: call the helper, then go where it says. the asm's
      // result is available at every destination, as it is for callbr
      SmallVector<Value *, 8> args(cbr->args());
      ci = CallInst::Create(moved, args, "", cbr->getIterator());
      Value *idx = ci;
      if (!asmTy->getReturnType()->isVoidTy()) {
        Value *result = ci;
        if (numIndirect) {
          result = ExtractValueInst::Create(ci, {0}, "", cbr->getIterator());
          idx = ExtractValueInst::Create(ci, {1}, "", cbr->getIterator());
        }
        cbr->replaceAllUsesWith(result);
      }
      if (numIndirect) {
        auto *sw = SwitchInst::Create(idx, cbr->getDefaultDest(), numIndirect,
                                      cbr->getIterator());
        for (unsigned k = 0; k < numIndirect; ++k)
          sw->addCase(ConstantInt::get(Type::getInt32Ty(Ctx), k + 1),
                      cbr->getIndirectDest(k));
      } else {
        UncondBrInst::Create(cbr->getDefaultDest(), cbr->getIterator());
      }
      cbr->eraseFromParent();
    }
    InlineFunctionInfo IFI;
    auto res = InlineFunction(*ci, IFI);
    if (!res.isSuccess())
      asmError(string("inlining lifted asm failed: ") +
               res.getFailureReason());
    moved->eraseFromParent();
  }
}
