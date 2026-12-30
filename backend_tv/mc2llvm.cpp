#include "llvm/BinaryFormat/Dwarf.h"
#include "llvm/IR/CFG.h"
#include "llvm/IR/IRBuilder.h"
#include "llvm/IR/InstIterator.h"
#include "llvm/IR/IntrinsicInst.h"
#include "llvm/IR/Mangler.h"
#include "llvm/IR/Verifier.h"
#include "llvm/MC/MCParser/MCTargetAsmParser.h"
#include "llvm/MC/MCSymbol.h"
#include "llvm/Support/LEB128.h"
#include "llvm/Support/ModRef.h"

#include "backend_tv/mc2llvm.h"
#include "llvm_util/llvm_optimizer.h"

#include <functional>

using namespace std;
using namespace llvm;
using namespace lifter;

////////////////////

Function *mc2llvm::copyFunctionToTarget(Function *f, const Twine &name) {
  auto newF = Function::Create(f->getFunctionType(),
                               GlobalValue::LinkageTypes::ExternalLinkage, name,
                               LiftedModule);
  // the lifter decides which registers a call preserves by the callee's
  // convention, e.g. RISC-V's riscv_vector_cc
  newF->setCallingConv(f->getCallingConv());
  if (f->hasFnAttribute(Attribute::NoReturn))
    newF->addFnAttr(Attribute::NoReturn);
  if (f->hasFnAttribute(Attribute::WillReturn))
    newF->addFnAttr(Attribute::WillReturn);
  if (f->hasRetAttribute(Attribute::NoAlias))
    newF->addRetAttr(Attribute::NoAlias);
  if (f->hasRetAttribute(Attribute::SExt))
    newF->addRetAttr(Attribute::SExt);
  if (f->hasRetAttribute(Attribute::ZExt))
    newF->addRetAttr(Attribute::ZExt);
  auto attr = f->getFnAttribute(Attribute::Memory);
  if (attr.hasAttribute(Attribute::Memory))
    newF->addFnAttr(attr);
  return newF;
}

void mc2llvm::rejectAssignedSymbol(const string &name) {
  for (auto &sym : Str->assignedSymbols) {
    if (demangle(sym) != name)
      continue;
    *out << "\nERROR: the symbol '" << name
         << "' is given a value by .set or similar; using it is not "
            "supported\n\n";
    exit(-1);
  }
}

Constant *mc2llvm::lazyAddGlobal(string newGlobal) {
  debug() << "  lazyAddGlobal '" << newGlobal << "'\n";
  rejectAssignedSymbol(newGlobal);

  {
    // These are names the backend synthesizes -- lowering llvm.memset to a
    // call to memset, for example -- so the mapping only applies when the
    // name does not appear in src at all. A program that declares its own
    // memset binds the assembly's call to that function instead, and
    // rewriting the name here would hide it.
    auto got = intrinsic_names.find(newGlobal);
    if (got != intrinsic_names.end() &&
        !srcFn->getParent()->getNamedValue(newGlobal))
      newGlobal = got->second;
  }

  if (auto *ty = synthesizedSinCosType(newGlobal))
    return createSinCos(newGlobal, ty);
  if (auto *ty = synthesizedBFloatTruncType(newGlobal))
    return createBFloatTrunc(newGlobal, ty);

  // is the global the address of a function?
  if (auto *f = srcFn->getParent()->getFunction(newGlobal)) {
    debug() << "  creating function '" << newGlobal << "'\n";
    return copyFunctionToTarget(f, newGlobal);
  }

  // the stack protector's failure handler. doDirectCall() lifts calls
  // to it as llvm.trap, but the symbol itself still needs a value. this
  // comes after the loop above so that a src declaration, if there is
  // one, is used instead
  if (newGlobal == "__stack_chk_fail") {
    auto *fn =
        Function::Create(FunctionType::get(Type::getVoidTy(Ctx), false),
                         GlobalValue::ExternalLinkage, newGlobal, LiftedModule);
    fn->addFnAttr(Attribute::NoReturn);
    fn->addFnAttr(Attribute::NoUnwind);
    return fn;
  }

  // globals that are definitions in the assembly can be lifted
  // directly. here we have to deal with a mix of literal and
  // symbolic data, and also deal with globals whose initializers
  // reference each other. we support the latter by creating an
  // initializer-free dummy variable right now, and then later
  // creating the actual thing we need
  for (const auto &g : Str->MF.MCglobals) {
    string name{demangle(g.name)};
    if (name != newGlobal)
      continue;
    debug() << "creating lifted global " << name << " from the assembly\n";
    // lookupSymbol() makes a code table of a global like this one; only a
    // reference from another global's initializer gets here
    if (dependsOnCodeBase(g)) {
      *out << "\nERROR: a global refers to '" << name
           << "', whose contents depend on code addresses; this is not "
              "supported\n\n";
      exit(-1);
    }
    auto size = g.data.size();
    debug() << "  section = " << g.section << "\n";

    vector<Type *> tys;
    vector<Constant *> vals;
    for (unsigned i = 0; i < size; ++i) {
      auto &data = g.data[i];
      if (holds_alternative<char>(data)) {
        tys.push_back(getIntTy(8));
        vals.push_back(ConstantInt::get(getIntTy(8), (uint8_t)get<char>(data)));
      } else if (auto *run = get_if<FillRun>(&data)) {
        auto *aty = ArrayType::get(getIntTy(8), run->count);
        tys.push_back(aty);
        if (run->value == 0) {
          vals.push_back(ConstantAggregateZero::get(aty));
        } else {
          vector<uint8_t> bytes(run->count, (uint8_t)run->value);
          vals.push_back(ConstantDataArray::get(Ctx, bytes));
        }
      } else if (holds_alternative<OffsetSym>(data)) {
        auto s = get<OffsetSym>(data);
        // LLVMglobals and deferredGlobs are keyed by demangled name; a
        // reference spelled .L.str has to find the .str that code refers to
        auto sym = demangleRef(s.sym);
        debug() << "  it's a symbol named " << sym << "\n";
        auto res = LLVMglobals.find(sym);
        Constant *con{nullptr};
        if (res == LLVMglobals.end()) {
          // ok, this global hasn't been lifted yet. but it might
          // already be in the deferred queue, in which case we can
          // use its dummy version.
          for (auto &def : deferredGlobs) {
            if (def.name == sym) {
              con = def.val;
              break;
            }
          }
          if (!con) {
            debug() << "  breaking recursive loop by deferring " << sym << "\n";
            auto *dummy =
                new GlobalVariable(*LiftedModule, getIntTy(8), false,
                                   GlobalValue::LinkageTypes::ExternalLinkage,
                                   nullptr, sym + "_tmp");
            deferredGlobs.push_back({.name = sym, .val = dummy});
            con = dummy;
          }
        } else {
          debug() << "  found it using regular lookup\n";
          con = res->second;
        }
        Constant *offset = getUnsignedIntConst(s.offset, 64);
        Constant *ptr = ConstantExpr::getPtrAdd(con, offset);
        tys.push_back(PointerType::get(Ctx, 0));
        vals.push_back(ptr);
      } else if (auto *le = get_if<LabelExpr>(&data)) {
        // a difference of code addresses, such as a compressed AArch64
        // jump table entry, which is the same wherever the code is
        auto v = evalCodeExpr(le->expr);
        assert(v.n == 0 && "dependsOnCodeBase() missed a code address");
        checkCodeValueFits(*le, v);
        auto *ty = getIntTy(8 * le->size);
        tys.push_back(ty);
        vals.push_back(ConstantInt::get(ty, v.k));
      } else {
        assert(false);
      }
    }
    // packed, so that each item sits at the offset the assembly gave it:
    // padding in the assembly is explicit, and an unpacked struct would
    // add more in front of a pointer that isn't 8-byte aligned
    auto *ty = StructType::create(tys, "", /*isPacked=*/true);
    auto initializer = ConstantStruct::get(ty, vals);
    auto *glob = new GlobalVariable(*LiftedModule, ty, g.readOnly,
                                    GlobalValue::LinkageTypes::ExternalLinkage,
                                    initializer, name);
    glob->setAlignment(g.align);
    return glob;
  }

  // globals that are only declarations have to be registered in
  // LLVM IR, but they don't show up anywhere in the assembly -- the
  // declaration is implicit. so here we find those and create them
  // in the lifted module
  if (auto *srcGV = srcFn->getParent()->getNamedGlobal(newGlobal);
      srcGV && srcGV->isDeclaration()) {
    debug() << "creating declaration for global variable " << newGlobal << "\n";
    debug() << "  linkage = " << srcGV->getLinkage() << "\n";
    auto *glob = new GlobalVariable(*LiftedModule, srcGV->getValueType(),
                                    srcGV->isConstant(),
                                    GlobalValue::LinkageTypes::ExternalLinkage,
                                    /*initializer=*/nullptr, newGlobal);
    glob->setAlignment(srcGV->getAlign());
    return glob;
  }

  // the stack protector's canary. the value doesn't matter: the canary
  // lives in the lifted frame, which src can't touch without UB, so the
  // epilogue's check passes on every src-defined execution. this comes
  // after the lookups above so that an asm or src definition wins
  if (newGlobal == "__stack_chk_guard") {
    auto *glob = new GlobalVariable(
        *LiftedModule, ArrayType::get(getIntTy(8), 8), true,
        GlobalValue::ExternalLinkage,
        ConstantDataArray::getString(Ctx, "77777777", false), newGlobal);
    glob->setAlignment(Align(8));
    return glob;
  }

  {
    /*
     * sometimes an intrinsic appears in tgt, but not src. there's
     * no principled way to deal with these, we'll special case them
     * here
     */
    auto got = implicit_intrinsics.find(newGlobal);
    if (got != implicit_intrinsics.end()) {
      auto *decl = Intrinsic::getOrInsertDeclaration(
          LiftedModule, Intrinsic::lookupIntrinsicID(newGlobal), got->second);
      assert(decl->getName() == newGlobal);
      return decl;
    }
  }

  *out << "ERROR: global symbol '" << newGlobal << "' not found\n";
  exit(-1);
}

Constant *mc2llvm::lookupGlobal(const string &name) {
  debug() << "lookupGlobal '" << name << "'\n";

  auto glob = LLVMglobals.find(name);
  if (glob != LLVMglobals.end())
    return glob->second;

  if (inlineAsmMode) {
    rejectAssignedSymbol(name);
    // declare the source module's symbol under its own name; see
    // inlineAsmMode
    auto *srcGV = srcFn->getParent()->getNamedValue(name);
    Constant *g{nullptr};
    if (auto *f = dyn_cast_or_null<Function>(srcGV)) {
      g = Function::Create(f->getFunctionType(), GlobalValue::ExternalLinkage,
                           name, LiftedModule);
    } else if (auto *gv = dyn_cast_or_null<GlobalVariable>(srcGV)) {
      g = new GlobalVariable(*LiftedModule, gv->getValueType(),
                             gv->isConstant(), GlobalValue::ExternalLinkage,
                             nullptr, name);
    } else {
      *out << "\nERROR: inline asm refers to symbol '" << name
           << "', which is not a function or global variable of the source "
              "module\n\n";
      exit(-1);
    }
    LLVMglobals[name] = g;
    return g;
  }

  auto *g = lazyAddGlobal(name);
  assert(g);
  LLVMglobals[name] = g;

  // lifting this one may have necessitated lifting other variables,
  // which we deferred, and created placeholders instead. fill those
  // in now. this may keep cascading for a while, no problem! our
  // overall goal here is to end up lifting the transitive closure
  // of stuff reachable from the function we're lifting, and nothing
  // else.
  while (!deferredGlobs.empty()) {
    debug() << "  processing a deferred global\n";
    auto def = deferredGlobs.at(0);
    deferredGlobs.erase(deferredGlobs.begin());
    // it may have been lifted since it was deferred -- a global that
    // refers to itself is deferred while it is being lifted -- and then
    // lifting it again would make a second, distinct copy
    Constant *g2;
    if (auto it = LLVMglobals.find(def.name); it != LLVMglobals.end()) {
      g2 = it->second;
    } else {
      g2 = lazyAddGlobal(def.name);
      LLVMglobals[def.name] = g2;
    }
    def.val->replaceAllUsesWith(g2);
    def.val->eraseFromParent();
  }

  return g;
}

void mc2llvm::codeExprError(const MCExpr *E, const string &why) {
  string str;
  raw_string_ostream os(str);
  MAI->printExpr(os, *E);
  *out << "\nERROR: unsupported code address expression '" << str
       << "': " << why << "\n\n";
  exit(-1);
}

// the assembler only accepts a value that fits its field, read as either
// signed or unsigned
void mc2llvm::checkCodeValueFits(const LabelExpr &le, CodeValue v) {
  unsigned bits = 8 * le.size;
  if (bits < 64 && !isIntN(bits, (int64_t)v.k) && !isUIntN(bits, v.k))
    codeExprError(le.expr, "its value, " + to_string((int64_t)v.k) +
                               ", does not fit in " + to_string(le.size) +
                               " bytes");
}

mc2llvm::CodeValue mc2llvm::evalCodeExpr(const MCExpr *E) {
  // arithmetic wraps mod 2^64, as the assembler's does
  switch (E->getKind()) {
  case MCExpr::Constant:
    return {(uint64_t)cast<MCConstantExpr>(E)->getValue(), 0};
  case MCExpr::SymbolRef: {
    auto *SR = cast<MCSymbolRefExpr>(E);
    if (SR->getSpecifier())
      codeExprError(E, "a symbol has a relocation specifier");
    auto name = SR->getSymbol().getName();
    auto &MF = Str->MF;
    auto it = MF.labelOffsets.find(name);
    if (it == MF.labelOffsets.end())
      codeExprError(E, "'" + name.str() +
                           "' is not a label in the function's code");
    if (!MF.layoutError.empty())
      codeExprError(E, "the layout of the code is unknown: " + MF.layoutError);
    return {it->second, 1};
  }
  case MCExpr::Unary: {
    auto *UE = cast<MCUnaryExpr>(E);
    auto v = evalCodeExpr(UE->getSubExpr());
    switch (UE->getOpcode()) {
    case MCUnaryExpr::Plus:
      return v;
    case MCUnaryExpr::Minus:
      return {0 - v.k, -v.n};
    case MCUnaryExpr::Not:
      if (v.n != 0)
        codeExprError(E, "~ of a code address");
      return {~v.k, 0};
    case MCUnaryExpr::LNot:
      break;
    }
    codeExprError(E, "the operator is not supported");
  }
  case MCExpr::Binary: {
    auto *BE = cast<MCBinaryExpr>(E);
    auto l = evalCodeExpr(BE->getLHS());
    auto r = evalCodeExpr(BE->getRHS());
    auto opc = BE->getOpcode();
    if (opc == MCBinaryExpr::Add)
      return {l.k + r.k, l.n + r.n};
    if (opc == MCBinaryExpr::Sub)
      return {l.k - r.k, l.n - r.n};
    // anything else is meaningful only for a constant, such as the
    // difference of two code addresses
    if (l.n != 0 || r.n != 0)
      codeExprError(E, "a code address is an operand of something other "
                       "than + or -");
    int64_t sl = l.k, sr = r.k;
    switch (opc) {
    case MCBinaryExpr::Mul:
      return {l.k * r.k, 0};
    case MCBinaryExpr::Div:
    case MCBinaryExpr::Mod:
      if (sr == 0 || (sl == INT64_MIN && sr == -1))
        codeExprError(E, "the division is undefined");
      return {(uint64_t)(opc == MCBinaryExpr::Div ? sl / sr : sl % sr), 0};
    case MCBinaryExpr::Shl:
    case MCBinaryExpr::AShr:
    case MCBinaryExpr::LShr:
      if (r.k >= 64)
        codeExprError(E, "the shift amount is out of range");
      if (opc == MCBinaryExpr::Shl)
        return {l.k << r.k, 0};
      if (opc == MCBinaryExpr::AShr)
        return {(uint64_t)(sl >> r.k), 0};
      return {l.k >> r.k, 0};
    case MCBinaryExpr::And:
      return {l.k & r.k, 0};
    case MCBinaryExpr::Or:
      return {l.k | r.k, 0};
    case MCBinaryExpr::Xor:
      return {l.k ^ r.k, 0};
    default:
      codeExprError(E, "the operator is not supported");
    }
  }
  case MCExpr::Specifier:
    codeExprError(E, "it has a relocation specifier");
  case MCExpr::Target:
    codeExprError(E, "it is target-specific");
  }
  llvm_unreachable("unknown MCExpr kind");
}

/*
 * the address of the start of the function's code. it's an unknown value,
 * aligned to a power of two no smaller than the function's size or any
 * alignment its code asks for, which keeps the function from straddling a
 * boundary of the range it's confined to:
 *  - RV64's small code model (medlow) puts the code within 2 GiB of
 *    address zero, above or below, which lets an absolute address fit a
 *    sign-extended 32-bit .word; the value is confined to that range
 *  - otherwise, the code may be anywhere
 */
Value *mc2llvm::getCodeBase() {
  if (codeBase)
    return codeBase;
  auto &MF = Str->MF;
  if (!MF.layoutError.empty()) {
    *out << "\nERROR: code addresses need the layout of the code, which is "
            "unknown: "
         << MF.layoutError << "\n\n";
    exit(-1);
  }
  constexpr uint64_t maxCodeSize = 1 << 20;
  if (MF.codeSize > maxCodeSize) {
    *out << "\nERROR: code addresses in a function of more than " << maxCodeSize
         << " bytes are not supported\n\n";
    exit(-1);
  }
  uint64_t align =
      PowerOf2Ceil(std::max<uint64_t>({MF.codeSize, MF.codeAlign.value(), 1}));
  auto *raw = createUnknownInt(64);
  auto &entry = liftedFn->getEntryBlock();
  raw->moveBefore(entry.getFirstInsertionPt());
  IRBuilder<> B(raw->getNextNode());
  Value *v = raw;
  if (ccTarget() == CCAssigner::Target::RISCV64 &&
      TM.getCodeModel() == CodeModel::Small)
    v = B.CreateSExt(B.CreateTrunc(v, getIntTy(32)), getIntTy(64));
  codeBase = B.CreateAnd(v, getUnsignedIntConst(~(align - 1), 64), "codebase");
  return codeBase;
}

const MCGlobal *mc2llvm::findMCGlobal(const string &name) {
  for (const auto &g : Str->MF.MCglobals)
    if (demangle(g.name) == name)
      return &g;
  return nullptr;
}

bool mc2llvm::dependsOnCodeBase(const MCGlobal &g) {
  for (auto &item : g.data) {
    auto *le = get_if<LabelExpr>(&item);
    if (!le)
      continue;
    auto v = evalCodeExpr(le->expr);
    if (v.n != 0 && v.n != 1)
      codeExprError(le->expr, "it is not a code address plus a constant, or "
                              "a constant");
    if (v.n == 1)
      return true;
  }
  return false;
}

/*
 * lift a global whose contents depend on codeBase as a local, filled in
 * on entry to the function, right after codeBase is computed. the
 * program can't tell the difference: such a global (a jump table) is
 * private to the code that reads it, and read-only
 */
Value *mc2llvm::createCodeTable(const MCGlobal &g) {
  auto name = demangle(g.name);
  debug() << "creating code table " << name << "\n";
  auto *base = cast<Instruction>(getCodeBase());
  IRBuilder<> B(base->getNextNode());

  vector<Type *> tys;
  vector<Value *> vals;
  for (auto &data : g.data) {
    if (holds_alternative<char>(data)) {
      tys.push_back(getIntTy(8));
      vals.push_back(ConstantInt::get(getIntTy(8), (uint8_t)get<char>(data)));
    } else if (auto *run = get_if<FillRun>(&data)) {
      auto *aty = ArrayType::get(getIntTy(8), run->count);
      tys.push_back(aty);
      if (run->value == 0) {
        vals.push_back(ConstantAggregateZero::get(aty));
      } else {
        vector<uint8_t> bytes(run->count, (uint8_t)run->value);
        vals.push_back(ConstantDataArray::get(Ctx, bytes));
      }
    } else if (auto *s = get_if<OffsetSym>(&data)) {
      tys.push_back(PointerType::get(Ctx, 0));
      vals.push_back(
          ConstantExpr::getPtrAdd(lookupGlobal(demangleRef(s->sym)),
                                  getUnsignedIntConst(s->offset, 64)));
    } else {
      auto &le = get<LabelExpr>(data);
      auto v = evalCodeExpr(le.expr);
      auto *ty = getIntTy(8 * le.size);
      tys.push_back(ty);
      if (v.n == 0) {
        checkCodeValueFits(le, v);
        vals.push_back(ConstantInt::get(ty, v.k));
      } else {
        // as the linker leaves it: the address, truncated to the field
        Value *addr = B.CreateAdd(base, getUnsignedIntConst(v.k, 64));
        vals.push_back(B.CreateTrunc(addr, ty));
      }
    }
  }
  auto *ty = StructType::create(tys, "", /*isPacked=*/true);
  auto *table = B.CreateAlloca(ty, nullptr, name);
  table->setAlignment(g.align);
  for (unsigned i = 0; i < vals.size(); ++i)
    B.CreateAlignedStore(vals[i], B.CreateStructGEP(ty, table, i), Align(1));
  return table;
}

Value *mc2llvm::lookupSymbol(const string &name) {
  if (inlineAsmMode)
    return lookupGlobal(name);
  if (auto it = codeTables.find(name); it != codeTables.end())
    return it->second;
  if (!LLVMglobals.contains(name))
    if (auto *g = findMCGlobal(name); g && dependsOnCodeBase(*g))
      return codeTables[name] = createCodeTable(*g);
  return lookupGlobal(name);
}

/*
 * the labels a jump table's entries name, or null if sym isn't a jump
 * table: a global from the assembly whose symbolic contents are all
 * expressions over code labels. a table of function pointers, say, isn't
 * one, and a branch through it stays an indirect call. labels at the same
 * address are the same target; the first in layout order stands for them
 */
const vector<string> *mc2llvm::getJumpTableLabels(const string &sym) {
  if (auto it = jumpTableLabels.find(sym); it != jumpTableLabels.end())
    return &it->second;
  auto *g = findMCGlobal(demangle(sym));
  if (!g)
    return nullptr;
  auto &MF = Str->MF;
  set<string> named;
  function<void(const MCExpr *)> collect = [&](const MCExpr *E) {
    if (auto *SR = dyn_cast<MCSymbolRefExpr>(E)) {
      auto name = SR->getSymbol().getName();
      if (MF.labelOffsets.contains(name))
        named.insert(name.str());
    } else if (auto *UE = dyn_cast<MCUnaryExpr>(E)) {
      collect(UE->getSubExpr());
    } else if (auto *BE = dyn_cast<MCBinaryExpr>(E)) {
      collect(BE->getLHS());
      collect(BE->getRHS());
    } else if (auto *SE = dyn_cast<MCSpecifierExpr>(E)) {
      collect(SE->getSubExpr());
    }
  };
  bool any = false;
  for (auto &item : g->data) {
    if (holds_alternative<OffsetSym>(item))
      return nullptr;
    if (auto *le = get_if<LabelExpr>(&item)) {
      any = true;
      collect(le->expr);
    }
  }
  if (!any)
    return nullptr;
  vector<string> labels;
  set<uint64_t> offsets;
  for (auto &bb : MF.BBs)
    if (named.contains(bb.getName()) &&
        offsets.insert(MF.labelOffsets.lookup(bb.getName())).second)
      labels.push_back(bb.getName());
  return &(jumpTableLabels[sym] = std::move(labels));
}

optional<string> mc2llvm::operandSymbol(const MCOperand &op) {
  if (!op.isExpr())
    return nullopt;
  auto *E = op.getExpr();
  if (auto *SE = dyn_cast<MCSpecifierExpr>(E))
    E = SE->getSubExpr();
  if (auto *BE = dyn_cast<MCBinaryExpr>(E);
      BE && isa<MCConstantExpr>(BE->getRHS()) &&
      (BE->getOpcode() == MCBinaryExpr::Add ||
       BE->getOpcode() == MCBinaryExpr::Sub))
    E = BE->getLHS();
  if (auto *SR = dyn_cast<MCSymbolRefExpr>(E))
    return SR->getSymbol().getName().str();
  return nullopt;
}

void mc2llvm::findDispatches() {
  auto &BBs = Str->MF.BBs;
  if (BBs.empty())
    return;
  auto clobber = [&](JTState &S, unsigned Reg) {
    for (auto it = S.begin(); it != S.end();)
      it = MRI->regsOverlap(it->first, Reg) ? S.erase(it) : std::next(it);
  };

  // dispatches give their blocks successors, which can reveal more of
  // them, so repeat until no new one turns up. edges are only ever added,
  // so what's known only shrinks; the last round's findings stand
  map<const MCInst *, pair<MCBasicBlock *, string>> found;
  set<const MCInst *> wired;
  for (;;) {
    found.clear();
    map<MCBasicBlock *, JTState> in;
    in[&BBs[0]] = {};
    vector<MCBasicBlock *> worklist{&BBs[0]};
    while (!worklist.empty()) {
      auto *bb = worklist.back();
      worklist.pop_back();
      auto S = in[bb];
      for (auto &I : bb->getInstrs()) {
        if (auto r = jtBranchReg(I)) {
          auto *v = jtLookup(S, *r);
          if (v && (v->kind == JTVal::Target || v->kind == JTVal::Entry) &&
              getJumpTableLabels(v->sym))
            found[&I] = {bb, v->sym};
        }
        auto update = jtTransfer(I, S);
        auto &desc = MCII->get(I.getOpcode());
        for (unsigned i = 0; i < desc.getNumDefs(); ++i)
          if (I.getOperand(i).isReg())
            clobber(S, I.getOperand(i).getReg());
        for (auto Reg : desc.implicit_defs())
          clobber(S, Reg);
        if (IA->isCall(I))
          S.clear();
        if (update)
          S[jtReg(update->first)] = update->second;
      }
      for (auto *succ : bb->getSuccs()) {
        auto it = in.find(succ);
        if (it == in.end()) {
          in[succ] = S;
          worklist.push_back(succ);
          continue;
        }
        JTState met;
        for (auto &[reg, v] : it->second)
          if (auto sv = S.find(reg); sv != S.end() && sv->second == v)
            met.emplace(reg, v);
        if (met != it->second) {
          it->second = std::move(met);
          worklist.push_back(succ);
        }
      }
    }
    bool more = false;
    for (auto &[I, where] : found) {
      if (!wired.insert(I).second)
        continue;
      more = true;
      for (auto &label : *getJumpTableLabels(where.second))
        where.first->addSucc(Str->MF.findBlockByName(label));
    }
    if (!more)
      break;
  }
  for (auto &[I, where] : found) {
    debug() << "jump table dispatch through " << where.second << " in block "
            << where.first->getName() << "\n";
    dispatches[I] = where.second;
  }
}

/*
 * jump through table sym to the label at the code address target holds.
 * the cases are the table's labels, by offset from codeBase; an address
 * that's none of them goes to a call that nothing in the source can
 * match, as falling off the end of the function does (see liftBlock()),
 * so it verifies only where the source is UB
 */
void mc2llvm::liftDispatch(Value *target, const string &sym) {
  auto *labels = getJumpTableLabels(sym);
  assert(labels);
  auto &MF = Str->MF;
  if (!badJumpBB) {
    badJumpBB = BasicBlock::Create(Ctx, "#badjump", liftedFn);
    auto *FT = FunctionType::get(Type::getVoidTy(Ctx), false);
    auto callee =
        LiftedModule->getOrInsertFunction("__backend_tv_bad_indirect_jump", FT);
    CallInst::Create(callee, {}, "", badJumpBB);
    new UnreachableInst(Ctx, badJumpBB);
  }
  auto *offset = createSub(jtBranchAddress(target), getCodeBase());
  auto *sw = SwitchInst::Create(offset, badJumpBB, labels->size(), LLVMBB);
  for (auto &label : *labels)
    sw->addCase(cast<ConstantInt>(
                    getUnsignedIntConst(MF.labelOffsets.lookup(label), 64)),
                getBBByName(label));
}

Value *mc2llvm::getMaskByType(Type *llvm_ty) {
  assert((llvm_ty->isIntegerTy() || llvm_ty->isVectorTy()) &&
         "getMaskByType only handles integer or vector type right now\n");
  // W - 1 for an integer, or a splat of it for a vector, W being the
  // (element) width
  return ConstantInt::get(llvm_ty, llvm_ty->getScalarSizeInBits() - 1);
}

// ask LLVM's Mangler what it calls each of the source's globals, rather than
// guess from how a symbol is spelled: ".LA" is a private @A, or else it's a
// symbol of its own, and only the source module can tell which
const mc2llvm::SourceSymbols &mc2llvm::getSourceSymbols() {
  if (sourceSymbols)
    return *sourceSymbols;
  auto &syms = sourceSymbols.emplace();
  Mangler mangler;
  for (auto &gv : srcFn->getParent()->global_values()) {
    // nameGlobals() names all but aliases and ifuncs
    if (!gv.hasName())
      continue;
    SmallString<64> sym;
    mangler.getNameWithPrefix(sym, &gv, /*CannotUsePrivateLabel=*/false);
    if (!syms.names.try_emplace(sym, gv.getName().str()).second)
      syms.ambiguous.insert(sym);
  }
  return syms;
}

string mc2llvm::demangle(const string &sym) {
  assert(sym != "");
  auto &names = getSourceSymbols().names;
  if (auto it = names.find(sym); it != names.end())
    return it->second;
  // a symbol that isn't one of the source's globals, such as a constant pool
  // entry or a libcall, keeps its name. but if that is also the name of a
  // source global, whose symbol is then something else, the two must not be
  // confused: with a private @.LCPI0_0, whose symbol is .L.LCPI0_0, the
  // symbol .LCPI0_0 is still llc's own constant. \01 makes a name that no
  // source global has: the symbol of @"\01x" is x, so the lookup above would
  // have found it
  if (srcFn->getParent()->getNamedValue(sym))
    return "\01" + sym;
  return sym;
}

string mc2llvm::demangleRef(const string &sym) {
  if (getSourceSymbols().ambiguous.contains(sym)) {
    *out << "\nERROR: more than one global in the source has the assembly "
            "symbol '"
         << sym << "'\n\n";
    exit(-1);
  }
  return demangle(sym);
}

mc2llvm::SymbolOperand mc2llvm::decodeSymbolOperand(const MCExpr *expr) {
  const MCExpr *orig = expr;
  SymbolOperand res;
  res.specifier = NO_SPECIFIER;
  if (auto *spec = dyn_cast<MCSpecifierExpr>(expr)) {
    res.specifier = spec->getSpecifier();
    expr = spec->getSubExpr();
  }
  // the code generator folds a constant offset from a symbol into the
  // operand, as in "adrp x0, g+4" and "add x0, x0, :lo12:g+4"
  if (auto *bin = dyn_cast<MCBinaryExpr>(expr)) {
    auto opc = bin->getOpcode();
    auto *c = dyn_cast<MCConstantExpr>(bin->getRHS());
    if (c && (opc == MCBinaryExpr::Add || opc == MCBinaryExpr::Sub)) {
      // unsigned, so that negating INT64_MIN is defined
      uint64_t v = c->getValue();
      res.offset = (int64_t)(opc == MCBinaryExpr::Sub ? 0 - v : v);
      expr = bin->getLHS();
    }
  }
  auto *sr = dyn_cast<MCSymbolRefExpr>(expr);
  if (!sr) {
    string str;
    raw_string_ostream os(str);
    MAI->printExpr(os, *orig);
    *out << "\nERROR: unsupported symbol operand '" << str << "'\n\n";
    exit(-1);
  }
  res.name = demangleRef(sr->getSymbol().getName().str());
  return res;
}

pair<Value *, uint16_t> mc2llvm::getExprVar(const MCExpr *expr) {
  auto sym = decodeSymbolOperand(expr);
  debug() << "getExprVar = " << sym.name << " + " << sym.offset << "\n";

  // lookupSymbol() exits with an error rather than failing to find one
  Value *globalVar = lookupSymbol(sym.name);
  assert(globalVar);
  if (sym.offset != 0)
    globalVar = createGEP(getIntTy(8), globalVar,
                          {getSignedIntConst(sym.offset, 64)}, nextName());
  return make_pair(globalVar, sym.specifier);
}

Value *mc2llvm::getHiTag(const string &sym) {
  auto &tag = hiTags[sym];
  if (!tag) {
    // made wherever lifting is now, then moved to the entry block, which
    // dominates every use. an opaque call rather than "freeze poison",
    // which the target optimizer may replace with a constant that two
    // symbols then share
    auto *I = createUnknownInt(64);
    auto &entry = liftedFn->getEntryBlock();
    I->moveBefore(entry.getFirstInsertionPt());
    tag = I;
  }
  return tag;
}

Value *mc2llvm::createUSHL(Value *a, Value *b) {
  auto size = getBitWidth(b);
  if (size > 8)
    b = createSExt(createTrunc(b, getIntTy(8)), b->getType());
  auto zero = getUnsignedIntConst(0, size);
  auto width = getUnsignedIntConst(size, size);
  auto c = createICmp(ICmpInst::Predicate::ICMP_SGT, b, zero);
  auto neg = createSub(zero, b);
  // Out-of-range LLVM shifts produce poison, discarded by these selects.
  // Use unsigned comparisons so negating the minimum count is safe too.
  auto posInRange = createICmp(ICmpInst::Predicate::ICMP_ULT, b, width);
  auto negInRange = createICmp(ICmpInst::Predicate::ICMP_ULT, neg, width);
  auto posRes = createSelect(posInRange, createRawShl(a, b), zero);
  auto negRes = createSelect(negInRange, createRawLShr(a, neg), zero);
  return createSelect(c, posRes, negRes);
}

Value *mc2llvm::createSSHL(Value *a, Value *b) {
  auto size = getBitWidth(b);
  if (size > 8)
    b = createSExt(createTrunc(b, getIntTy(8)), b->getType());
  auto zero = getUnsignedIntConst(0, size);
  auto width = getUnsignedIntConst(size, size);
  auto c = createICmp(ICmpInst::Predicate::ICMP_SGT, b, zero);
  auto neg = createSub(zero, b);
  auto posInRange = createICmp(ICmpInst::Predicate::ICMP_ULT, b, width);
  auto posRes = createSelect(posInRange, createRawShl(a, b), zero);
  // Clamp arithmetic right shifts to sign fill instead of wrapping the count.
  auto rightAmount = createUMin(neg, getUnsignedIntConst(size - 1, size));
  auto negRes = createRawAShr(a, rightAmount);
  return createSelect(c, posRes, negRes);
}

Value *mc2llvm::rev(Value *in, unsigned eltSize, unsigned amt) {
  assert(eltSize == 8 || eltSize == 16 || eltSize == 32);
  assert(getBitWidth(in) == 64 || getBitWidth(in) == 128);
  if (getBitWidth(in) == 64)
    in = createZExt(in, getIntTy(128));
  Value *rev = getUndefVec(128 / eltSize, eltSize);
  in = createBitCast(in, getVecTy(eltSize, 128 / eltSize));
  for (unsigned i = 0; i < (128 / amt); ++i) {
    auto innerCount = amt / eltSize;
    for (unsigned j = 0; j < innerCount; j++) {
      auto elt = createExtractElement(in, (i * innerCount) + j);
      rev =
          createInsertElement(rev, elt, (i * innerCount) + innerCount - j - 1);
    }
  }
  return rev;
}

Value *mc2llvm::dupElts(Value *v, unsigned numElts, unsigned eltSize) {
  [[maybe_unused]] unsigned w = numElts * eltSize;
  assert(w == 64 || w == 128);
  return splat(v, numElts, eltSize);
}

Value *mc2llvm::concat(Value *a, Value *b) {
  int wa = getBitWidth(a);
  int wb = getBitWidth(b);
  auto wide_a = createZExt(a, getIntTy(wa + wb));
  auto wide_b = createZExt(b, getIntTy(wa + wb));
  auto shifted_a = createRawShl(wide_a, getUnsignedIntConst(wb, wa + wb));
  return createOr(shifted_a, wide_b);
}

Value *mc2llvm::createCheckedUDiv(Value *a, Value *b,
                                  llvm::Value *ifDivByZero) {
  // division by zero is UB for LLVM
  unsigned size = getBitWidth(a);
  unsigned sizeb = getBitWidth(b);
  assert(size == sizeb);

  auto divBB = BasicBlock::Create(Ctx, "", liftedFn);
  auto retBB = BasicBlock::Create(Ctx, "", liftedFn);

  auto intTy = getIntTy(size);
  auto zero = getUnsignedIntConst(0, size);

  auto resPtr = createAlloca(intTy, getUnsignedIntConst(1, 64), "");
  createStore(ifDivByZero, resPtr);
  auto RHSIsZero = createICmp(ICmpInst::Predicate::ICMP_EQ, b, zero);
  createBranch(RHSIsZero, retBB, divBB);

  LLVMBB = divBB;
  auto divResult = createUDiv(a, b);
  createStore(divResult, resPtr);
  createBranch(retBB);

  LLVMBB = retBB;
  auto result = createLoad(intTy, resPtr);
  return result;
}

Value *mc2llvm::createCheckedSDiv(Value *a, Value *b, llvm::Value *ifDivByZero,
                                  llvm::Value *ifOverflow) {
  // division by zero and INT_MIN / -1 is UB for LLVM
  unsigned size = getBitWidth(a);
  unsigned sizeb = getBitWidth(b);
  assert(size == sizeb);

  auto checkOverflowBB = BasicBlock::Create(Ctx, "", liftedFn);
  auto overflowBB = BasicBlock::Create(Ctx, "", liftedFn);
  auto divBB = BasicBlock::Create(Ctx, "", liftedFn);
  auto retBB = BasicBlock::Create(Ctx, "", liftedFn);

  auto intTy = getIntTy(size);
  auto allOnes = getAllOnesConst(size);
  auto zero = getUnsignedIntConst(0, size);

  auto resPtr = createAlloca(intTy, getUnsignedIntConst(1, 64), "");
  createStore(ifDivByZero, resPtr);
  auto RHSIsZero = createICmp(ICmpInst::Predicate::ICMP_EQ, b, zero);
  createBranch(RHSIsZero, retBB, checkOverflowBB);

  LLVMBB = checkOverflowBB;
  auto intMin = getSignedMinConst(size);
  auto LHSIsIntMin = createICmp(ICmpInst::Predicate::ICMP_EQ, a, intMin);
  auto RHSIsAllOnes = createICmp(ICmpInst::Predicate::ICMP_EQ, b, allOnes);
  auto isOverflow = createAnd(LHSIsIntMin, RHSIsAllOnes);
  createBranch(isOverflow, overflowBB, divBB);

  LLVMBB = overflowBB;
  createStore(ifOverflow, resPtr);
  createBranch(retBB);

  LLVMBB = divBB;
  auto divResult = createSDiv(a, b);
  createStore(divResult, resPtr);
  createBranch(retBB);

  LLVMBB = retBB;
  auto result = createLoad(intTy, resPtr);
  return result;
}

Value *mc2llvm::createCheckedURem(Value *a, Value *b,
                                  llvm::Value *ifDivByZero) {
  // division by zero (and thus the remainder) is UB for LLVM
  unsigned size = getBitWidth(a);
  unsigned sizeb = getBitWidth(b);
  assert(size == sizeb);

  auto remBB = BasicBlock::Create(Ctx, "", liftedFn);
  auto retBB = BasicBlock::Create(Ctx, "", liftedFn);

  auto intTy = getIntTy(size);
  auto zero = getUnsignedIntConst(0, size);

  auto resPtr = createAlloca(intTy, getUnsignedIntConst(1, 64), "");
  createStore(ifDivByZero, resPtr);
  auto RHSIsZero = createICmp(ICmpInst::Predicate::ICMP_EQ, b, zero);
  createBranch(RHSIsZero, retBB, remBB);

  LLVMBB = remBB;
  auto remResult = createURem(a, b);
  createStore(remResult, resPtr);
  createBranch(retBB);

  LLVMBB = retBB;
  auto result = createLoad(intTy, resPtr);
  return result;
}

Value *mc2llvm::createCheckedSRem(Value *a, Value *b, llvm::Value *ifDivByZero,
                                  llvm::Value *ifOverflow) {
  // division by zero and INT_MIN / -1 (and thus the remainder) is UB for LLVM
  unsigned size = getBitWidth(a);
  unsigned sizeb = getBitWidth(b);
  assert(size == sizeb);

  auto checkOverflowBB = BasicBlock::Create(Ctx, "", liftedFn);
  auto overflowBB = BasicBlock::Create(Ctx, "", liftedFn);
  auto remBB = BasicBlock::Create(Ctx, "", liftedFn);
  auto retBB = BasicBlock::Create(Ctx, "", liftedFn);

  auto intTy = getIntTy(size);
  auto allOnes = getAllOnesConst(size);
  auto zero = getUnsignedIntConst(0, size);

  auto resPtr = createAlloca(intTy, getUnsignedIntConst(1, 64), "");
  createStore(ifDivByZero, resPtr);
  auto RHSIsZero = createICmp(ICmpInst::Predicate::ICMP_EQ, b, zero);
  createBranch(RHSIsZero, retBB, checkOverflowBB);

  LLVMBB = checkOverflowBB;
  auto intMin = getSignedMinConst(size);
  auto LHSIsIntMin = createICmp(ICmpInst::Predicate::ICMP_EQ, a, intMin);
  auto RHSIsAllOnes = createICmp(ICmpInst::Predicate::ICMP_EQ, b, allOnes);
  auto isOverflow = createAnd(LHSIsIntMin, RHSIsAllOnes);
  createBranch(isOverflow, overflowBB, remBB);

  LLVMBB = overflowBB;
  createStore(ifOverflow, resPtr);
  createBranch(retBB);

  LLVMBB = remBB;
  auto remResult = createSRem(a, b);
  createStore(remResult, resPtr);
  createBranch(retBB);

  LLVMBB = retBB;
  auto result = createLoad(intTy, resPtr);
  return result;
}

void mc2llvm::assertTrue(Value *cond) {
  assert(cond->getType()->getIntegerBitWidth() == 1 && "assert requires i1");
  CallInst::Create(assertDecl, {cond}, "", LLVMBB);
}

void mc2llvm::assertSame(Value *a, Value *b) {
  auto *c = createICmp(ICmpInst::Predicate::ICMP_EQ, a, b);
  assertTrue(c);
}

Value *mc2llvm::guardIntegerABI(Value *value, Value *valid) {
  auto *ty = value->getType();
  assert(ty->isIntegerTy() && valid->getType()->isIntegerTy(1));
  // Invalid representations become poison, rather than immediate UB: source
  // poison may legally be returned or passed without satisfying the extension.
  // Hide the select behind a helper until after optimization, which could
  // otherwise refine away its poison arm and erase the ABI check.
  auto &decl = integerABICheckDecls[getBitWidth(ty)];
  if (!decl) {
    string baseName = "__backend_tv_abi_i" + to_string(getBitWidth(ty));
    string name = baseName;
    for (unsigned suffix = 0; srcFn->getParent()->getNamedValue(name) ||
                              LiftedModule->getNamedValue(name);
         ++suffix)
      name = baseName + "." + to_string(suffix);
    auto *fnTy = FunctionType::get(ty, {ty, getIntTy(1)}, false);
    auto *fn = Function::Create(fnTy, GlobalValue::ExternalLinkage, name,
                                LiftedModule);
    fn->addFnAttr(Attribute::NoCallback);
    fn->addFnAttr(Attribute::NoFree);
    fn->addFnAttr(Attribute::NoSync);
    fn->addFnAttr(Attribute::NoUnwind);
    fn->addFnAttr(Attribute::WillReturn);
    fn->setMemoryEffects(MemoryEffects::none());
    decl = fn;
  }
  return CallInst::Create(cast<Function>(decl), {value, valid}, nextName(),
                          LLVMBB);
}

void mc2llvm::doDirectCall(unsigned opNum) {
  debug() << "in doDirectCall\n";

  auto &op0 = CurInst->getOperand(opNum);
  assert(op0.isExpr());
  // a call to an address past the start of a function isn't a call to any
  // function that we know about
  if (decodeSymbolOperand(op0.getExpr()).offset != 0) {
    *out << "\nERROR: calls to a symbol plus an offset are not supported\n\n";
    exit(-1);
  }
  auto [expr, _] = getExprVar(op0.getExpr());
  assert(expr);
  string calleeName = (string)expr->getName();

  debug() << " callee is " << calleeName << "\n";

  if (calleeName == "__stack_chk_fail") {
    createTrap();
    return;
  }

  // the backend calls __truncsfbf2 or __truncdfbf2 in place of an fptrunc,
  // so src has no call for findSourceCall() to find. the call site facts
  // that doCall() reads come from a call that is never inserted: the C
  // calling convention and no attributes, as for any libcall
  if (synthesizedBFloatTruncType(calleeName)) {
    auto *fn = cast<Function>(expr);
    auto *site = CallInst::Create(
        fn, {PoisonValue::get(fn->getFunctionType()->getParamType(0))});
    doCall(FunctionCallee{fn}, site, calleeName);
    site->deleteValue();
    return;
  }

  debug() << "lifting a direct call, callee is: '" << calleeName << "'\n";
  // expr is not necessarily a function: src can do `call void @g0()' where
  // @g0 is a global variable, which is a call through a constant pointer.
  // directCallType() handles that, alongside the signature choice.
  auto *llvmCI = findSourceCall(expr);
  auto *fnTy = directCallType(*llvmCI, expr);
  if (fnTy->isVarArg()) {
    *out << "\nERROR: varargs not supported\n\n";
    exit(-1);
  }
  FunctionCallee FC{fnTy, expr};
  doCall(FC, llvmCI, calleeName);
}

void mc2llvm::doCall(FunctionCallee FC, CallInst *llvmCI,
                     const string &calleeName) {
  debug() << "entering doCall()\n";
  assert(llvmCI);

  // LangRef makes a call whose convention differs from its callee's UB, so
  // the call site's convention is the one the assembly had to follow.
  // checkSupport() has already vetted it, for direct and indirect calls
  // alike; this repeats that check where the convention is used
  auto siteCC = llvmCI->getCallingConv();
  checkCallingConv(siteCC);
  checkCall(FC, siteCC);

  auto args = marshallArgs(FC.getFunctionType(), *llvmCI);

  // ugh -- these functions have an LLVM "immediate" as their last
  // argument; this is not present in the assembly at all, we have
  // to provide it by hand
  bool returnsDestPtr = false;
  if (calleeName == "llvm.memset.p0.i64" ||
      calleeName == "llvm.memset.p0.i32" ||
      calleeName == "llvm.memcpy.p0.p0.i64" ||
      calleeName == "llvm.memmove.p0.p0.i64") {
    args[3] = getBoolConst(false);
    // the assembly called libc memset/memcpy/memmove, which return their
    // destination argument; we model them with LLVM intrinsics that return
    // void, so the return register has to be written by hand below
    returnsDestPtr = true;
  }

  auto CI = CallInst::Create(FC, args, "", LLVMBB);
  CI->setCallingConv(siteCC);

  if (llvmCI->hasFnAttr(Attribute::NoReturn))
    CI->addFnAttr(Attribute::NoReturn);
  // a call-site memory attribute (e.g. "call @f() memory(none)") is a fact
  // about this call, so it holds for the lifted call as well; without it
  // the target call may write memory the source call can't, which
  // Alive2's call-state matching doesn't handle
  auto memAttr = llvmCI->getAttributes().getFnAttr(Attribute::Memory);
  if (memAttr.isValid())
    CI->addFnAttr(memAttr);
  // NB we have to check for both function attributes and call site
  // attributes
  bool sext = llvmCI->hasRetAttr(Attribute::SExt);
  bool zext = llvmCI->hasRetAttr(Attribute::ZExt);
  if (auto calledFn = llvmCI->getCalledFunction()) {
    sext |= calledFn->hasRetAttribute(Attribute::SExt);
    zext |= calledFn->hasRetAttribute(Attribute::ZExt);
  }

  markCallStack(callStackArgBytes);
  auto RV = enforceSExtZExt(CI, sext, zext);

  // the arguments have been read, and the result isn't in place yet
  clobberCallerSaved(FC, siteCC);

  if (returnsDestPtr) {
    writeIntReturnReg(0, args[0]);
    return;
  }

  auto retTy = FC.getFunctionType()->getReturnType();
  if (retTy->isVoidTy())
    return;
  auto retLoc = newCC(retTy).retLoc();
  if (retTy->isIntegerTy() || retTy->isPointerTy()) {
    // checkSupport() vets the lifted function's own return type, but nothing
    // vets the ones it calls, so a callee returning a value too wide for the
    // registers arrives here.
    if (!canPlace(retLoc)) {
      *out << "\nERROR: Unsupported Function Return: a " << getBitWidth(retTy)
           << "-bit value would be returned at " << toString(retLoc)
           << " by a callee, which we don't support yet\n\n";
      exit(-1);
    }
    auto limbs = retLoc.limbs.size() > 1 ? splitIntoLimbs(RV, retLoc.limbBits)
                                         : vector<Value *>{RV};
    for (unsigned i = 0, n = retLoc.limbs.size(); i != n; ++i) {
      assert(retLoc.limbs[i].inReg);
      writeIntReturnReg(retLoc.limbs[i].reg, limbs[i]);
    }
  } else {
    assert(retTy->isFloatingPointTy() || retTy->isVectorTy());
    writeFPOrVectorReturn(RV, retLoc);
  }
}

Instruction *mc2llvm::getCurLLVMInst() {
  return (Instruction *)(CurInst->getLoc().getPointer());
}

// Prefer the call site's signature. LLVM lets it differ from the callee's
// declaration -- `call void @g0()' against `declare void @g0(i32)' is legal
// -- and the assembly was generated from the call site, so it is what says
// how many arguments were really passed. Indexing the declaration's
// parameters into a shorter argument list used to trip an assertion inside
// LLVM. When the symbol is not a function at all, as in a call to a global
// variable, the call site is the only signature there is.
//
// Two cases have to fall back to the declaration. A variadic call site does
// not list its variadic arguments, so it under-describes the call: for
// `call void (ptr, ...) @g0(ptr %0, i32 42)' the site has one parameter and
// the assembly passed two. And where the backend synthesized the callee --
// lowering llvm.memset.p0.i32 into a call to memset, which we map to
// llvm.memset.p0.i64 -- the arguments belong to that synthesized callee.
FunctionType *mc2llvm::directCallType(const CallInst &CI, const Value *callee) {
  auto *siteTy = CI.getFunctionType();
  auto *fn = dyn_cast<Function>(callee);
  if (!fn)
    return siteTy;
  auto *srcCallee = dyn_cast_or_null<Function>(CI.getCalledOperand());
  bool sameFn = srcCallee && srcCallee->getName() == fn->getName();
  if (siteTy->isVarArg() || !sameFn)
    return fn->getFunctionType();
  return siteTy;
}

Intrinsic::ID mc2llvm::intrinsicFor(StringRef name) const {
  // lookupIntrinsicID() asserts that it is given an llvm.* name
  if (name.starts_with("llvm."))
    return Intrinsic::lookupIntrinsicID(name);
  // a libcall name the backend synthesizes, such as memset, when the source
  // declares a function of that name, so lazyAddGlobal() kept it
  auto got = intrinsic_names.find(name.str());
  if (got == intrinsic_names.end())
    return Intrinsic::not_intrinsic;
  return Intrinsic::lookupIntrinsicID(got->second);
}

// narrow op to dstTy, rounding to odd: a finite value is rounded toward
// zero, which turns an overflow into the largest finite number, and then if
// the result is inexact its least significant bit is set. infinities and
// zeros convert exactly. the result for a NaN is unspecified: callers
// replace it with their target's NaN. op and dstTy may be vectors
Value *mc2llvm::createRoundOddTrunc(Value *op, Type *dstTy) {
  auto *srcTy = op->getType();
  auto *decl = Intrinsic::getOrInsertDeclaration(
      LiftedModule, Intrinsic::fptrunc_round, {dstTy, srcTy});
  auto *md = MetadataAsValue::get(Ctx, MDString::get(Ctx, "round.towardzero"));
  Value *rtz = CallInst::Create(decl, {op, md}, nextName(), LLVMBB);
  // inexact: the truncated value doesn't convert back to op. for an
  // infinity or a NaN this is false
  auto *inexact = createFCmp(FCmpInst::FCMP_ONE, createFPExt(rtz, srcTy), op);
  unsigned bits = dstTy->getScalarSizeInBits();
  auto *intTy = dstTy->getWithNewType(Type::getIntNTy(Ctx, bits));
  auto *odd = createBitCast(
      createOr(createBitCast(rtz, intTy), ConstantInt::get(intTy, 1)), dstTy);
  return createSelect(inexact, odd, rtz);
}

// the inliner, even for an alwaysinline callee, refuses a callee whose
// "target-cpu" or "target-features" differ from the caller's (see
// TargetTransformInfo::areInlineCompatible). the lifted function has
// srcFn's, which llc's -mcpu and -mattr put there, so a helper that the
// lifter synthesizes has to have them too, or it stays a call
void mc2llvm::copyTargetAttrs(Function *fn) const {
  for (auto kind : {"target-cpu", "target-features", "tune-cpu"})
    if (srcFn->hasFnAttribute(kind))
      fn->addFnAttr(srcFn->getFnAttribute(kind));
}

Type *mc2llvm::synthesizedSinCosType(StringRef name) const {
  if (srcFn->getParent()->getNamedValue(name))
    return nullptr;
  if (name == "sincos")
    return Type::getDoubleTy(Ctx);
  if (name == "sincosf")
    return Type::getFloatTy(Ctx);
  return nullptr;
}

// void sincos(double x, double *s, double *c), defined in terms of the
// intrinsics that src calls. it's always inlined, so that the optimized
// target calls llvm.sin and llvm.cos just as src does
Function *mc2llvm::createSinCos(const string &name, Type *ty) {
  auto *ptrTy = PointerType::get(Ctx, 0);
  auto *fnTy =
      FunctionType::get(Type::getVoidTy(Ctx), {ty, ptrTy, ptrTy}, false);
  auto *fn =
      Function::Create(fnTy, GlobalValue::InternalLinkage, name, LiftedModule);
  fn->addFnAttr(Attribute::AlwaysInline);
  copyTargetAttrs(fn);
  auto *bb = BasicBlock::Create(Ctx, "", fn);
  IRBuilder<> B(bb);
  auto *x = fn->getArg(0);
  B.CreateAlignedStore(B.CreateUnaryIntrinsic(Intrinsic::sin, x), fn->getArg(1),
                       Align(1));
  B.CreateAlignedStore(B.CreateUnaryIntrinsic(Intrinsic::cos, x), fn->getArg(2),
                       Align(1));
  B.CreateRetVoid();
  return fn;
}

Type *mc2llvm::synthesizedBFloatTruncType(StringRef name) const {
  if (srcFn->getParent()->getNamedValue(name))
    return nullptr;
  if (name == "__truncsfbf2")
    return Type::getFloatTy(Ctx);
  if (name == "__truncdfbf2")
    return Type::getDoubleTy(Ctx);
  return nullptr;
}

// bfloat __truncsfbf2(float x) and bfloat __truncdfbf2(double x). no ISA
// or ABI document specifies these helpers -- the RISC-V run-time helper
// ABI, riscv-rtabi.adoc, is an empty stub -- so they follow the LLVM
// tree's own implementation, compiler-rt's fp_trunc_impl.inc:
//
// - a value that isn't a NaN is rounded to nearest, ties to even, whatever
//   the dynamic rounding mode is, keeping subnormals: an fptrunc
// - for float, whose exponent is as wide as bfloat's, a NaN whose low 16
//   bits are zero is simply truncated, so a signaling NaN stays signaling
// - any other NaN keeps its sign, gets the quiet bit, and keeps the top 6
//   bits of the payload below the quiet bit
//
// where the result goes, NaN-boxed in fa0 on RV64, is the ABI's business,
// and the call lowering handles it. it's always inlined, like sincos
Function *mc2llvm::createBFloatTrunc(const string &name, Type *ty) {
  auto *bfTy = Type::getBFloatTy(Ctx);
  auto *i16Ty = getIntTy(16);
  auto *fnTy = FunctionType::get(bfTy, {ty}, false);
  auto *fn =
      Function::Create(fnTy, GlobalValue::InternalLinkage, name, LiftedModule);
  fn->addFnAttr(Attribute::AlwaysInline);
  copyTargetAttrs(fn);
  fn->setMemoryEffects(MemoryEffects::none());
  auto *bb = BasicBlock::Create(Ctx, "", fn);
  IRBuilder<> B(bb);
  auto *x = fn->getArg(0);

  unsigned srcBits = ty->getPrimitiveSizeInBits();
  // trailing significand bits: 23 or 52, and bfloat's 7
  unsigned srcFracBits = ty->getFltSemantics().precision - 1;
  const unsigned dstFracBits = 7;
  auto *srcIntTy = getIntTy(srcBits);
  auto *bits = B.CreateBitCast(x, srcIntTy);

  // sign | infinite exponent | quiet bit | top payload bits
  auto *sign =
      B.CreateShl(B.CreateTrunc(B.CreateLShr(bits, srcBits - 1), i16Ty), 15);
  auto *payload = B.CreateAnd(
      B.CreateTrunc(B.CreateLShr(bits, srcFracBits - dstFracBits), i16Ty),
      (1u << (dstFracBits - 1)) - 1);
  Value *nanBits =
      B.CreateOr(B.CreateOr(sign, payload), ConstantInt::get(i16Ty, 0x7fc0));
  if (ty->isFloatTy()) {
    auto *lowZero =
        B.CreateICmpEQ(B.CreateAnd(bits, ConstantInt::get(srcIntTy, 0xffff)),
                       ConstantInt::get(srcIntTy, 0));
    auto *truncated = B.CreateTrunc(B.CreateLShr(bits, 16), i16Ty);
    nanBits = B.CreateSelect(lowZero, truncated, nanBits);
  }

  auto *isNaN = B.CreateFCmpUNO(x, x);
  B.CreateRet(B.CreateSelect(isNaN, B.CreateBitCast(nanBits, bfTy),
                             B.CreateFPTrunc(x, bfTy)));
  return fn;
}

namespace {

// Whether lifting a call from a or from b would come out the same: the
// lifters read only these facts from the source call. Anything that
// doDirectCall(), doCall(), or the targets' doIndirectCall() or marshallArgs()
// starts reading from the source call has to be compared here too.
// CallBase::paramHasAttr(), hasRetAttr() and hasFnAttr() also consult the
// called function's declaration, so its attributes are covered.
bool sameCallSiteFacts(const CallInst &a, FunctionType *aTy, const CallInst &b,
                       FunctionType *bTy) {
  if (aTy != bTy || a.getCallingConv() != b.getCallingConv() ||
      a.arg_size() != b.arg_size())
    return false;
  for (auto kind : {Attribute::SExt, Attribute::ZExt})
    if (a.hasRetAttr(kind) != b.hasRetAttr(kind))
      return false;
  if (a.hasFnAttr(Attribute::NoReturn) != b.hasFnAttr(Attribute::NoReturn))
    return false;
  if (a.getAttributes().getFnAttr(Attribute::Memory) !=
      b.getAttributes().getFnAttr(Attribute::Memory))
    return false;
  for (unsigned i = 0; i < a.arg_size(); ++i)
    for (auto kind : {Attribute::SExt, Attribute::ZExt, Attribute::StructRet,
                      Attribute::InReg})
      if (a.paramHasAttr(i, kind) != b.paramHasAttr(i, kind))
        return false;
  return true;
}

} // namespace

// Debug line info says which source instruction each assembly instruction
// came from, but it can't always say: when the backend merges calls, as tail
// merging does with the same call in both arms of a branch, the merged call
// gets line 0, "no location". And a call that has no .loc of its own takes
// the line of whatever came before it.
//
// The lifter doesn't need to know which source call this was, though, only
// facts about it that it uses to lift the call. So believe the line info
// when it names a call to the same callee, and otherwise find every source
// call that the assembly call might have come from: if they all agree on
// those facts, any of them will do.
//
// In handwritten assembly, a .loc is only the author's claim. llc gives a
// merged call line 0, but nothing keeps the author from naming just one of
// the source calls that a call stands for, so there they all have to agree.
CallInst *mc2llvm::findSourceCall(Value *callee) {
  bool indirect = !callee;
  string name = indirect ? "" : callee->getName().str();
  auto id = indirect ? Intrinsic::not_intrinsic : intrinsicFor(name);
  // a sincos call stands for the llvm.sin and llvm.cos (or llvm.sincos)
  // call it replaced
  auto *sinCosTy = indirect ? nullptr : synthesizedSinCosType(name);

  // a call the line info can be believed about: a direct call to the same
  // function, global, or intrinsic, or an indirect call for an indirect one
  auto matches = [&](const CallInst &CI) {
    auto *op = CI.getCalledOperand()->stripPointerCasts();
    if (indirect)
      return !isa<Function>(op);
    if (auto *gv = dyn_cast<GlobalValue>(op); gv && gv->getName() == name)
      return true;
    auto *fn = dyn_cast<Function>(op);
    if (fn && sinCosTy) {
      auto iid = fn->getIntrinsicID();
      return (iid == Intrinsic::sin || iid == Intrinsic::cos ||
              iid == Intrinsic::sincos) &&
             fn->getFunctionType()->getParamType(0) == sinCosTy;
    }
    return fn && id != Intrinsic::not_intrinsic && fn->getIntrinsicID() == id;
  };

  if (auto *CI = dyn_cast_or_null<CallInst>(getCurLLVMInst());
      CI && !CI->isInlineAsm() && matches(*CI)) {
    if (opts.handwrittenAsm) {
      auto typeOf = [&](const CallInst &c) {
        return indirect ? c.getFunctionType() : directCallType(c, callee);
      };
      for (auto &i : instructions(*srcFn)) {
        auto *other = dyn_cast<CallInst>(&i);
        if (!other || other->isInlineAsm() || !matches(*other) ||
            sameCallSiteFacts(*CI, typeOf(*CI), *other, typeOf(*other)))
          continue;
        *out << "\nERROR: the .loc of a call to "
             << (indirect ? string("a function pointer") : name)
             << " can't be trusted in handwritten assembly, and the source "
                "calls it might stand for differ in their signatures or "
                "attributes\n\n";
        exit(-1);
      }
    }
    return CI;
  }

  // Otherwise, every source call the assembly call could have come from. For
  // a direct call that includes indirect source calls, since the backend
  // can fold a call through a known pointer into a direct one. For an
  // indirect call it includes direct calls, which the backend calls through
  // the GOT in some configurations; we can't tell those apart, so finding
  // one is an error. Intrinsics that the backend turns into libcalls call
  // them directly. The __backend_tv_ helpers come from source-side inline
  // asm that has been lifted, and the assembly can't call them.
  // source-side inline asm has already been replaced by calls to
  // __backend_tv_ helpers, so no inline asm call is left to consider
  auto candidate = [&](const CallInst &CI) {
    assert(!CI.isInlineAsm());
    auto *fn = CI.getCalledFunction();
    if (indirect)
      return !fn ||
             !(fn->isIntrinsic() || fn->getName().starts_with("__backend_tv_"));
    return matches(CI) || !fn;
  };

  CallInst *found = nullptr;
  FunctionType *foundTy = nullptr;
  for (auto &i : instructions(*srcFn)) {
    auto *CI = dyn_cast<CallInst>(&i);
    if (!CI || !candidate(*CI))
      continue;
    if (indirect && CI->getCalledFunction()) {
      *out << "\nERROR: debug info doesn't identify the source call of an "
              "indirect call, and it may have come from the direct call to "
           << CI->getCalledFunction()->getName().str() << "\n\n";
      exit(-1);
    }
    auto *ty = indirect ? CI->getFunctionType() : directCallType(*CI, callee);
    if (!found) {
      found = CI;
      foundTy = ty;
    } else if (!sameCallSiteFacts(*found, foundTy, *CI, ty)) {
      *out << "\nERROR: debug info doesn't identify the source call of a "
              "call to "
           << (indirect ? string("a function pointer") : name)
           << ", and the source calls it might have come from differ in "
              "their signatures or attributes\n\n";
      exit(-1);
    }
  }
  if (!found) {
    *out << "\nERROR: can't locate corresponding source-side call "
            "instruction\n\n";
    exit(-1);
  }
  debug() << "source call found by callee, not by debug info\n";
  return found;
}

void mc2llvm::storeToMemoryValOffset(Value *base, Value *offset, uint64_t size,
                                     Value *val) {
  // Create a GEP instruction based on a byte addressing basis (8 bits)
  // returning pointer to base + offset
  assert(base);
  auto ptr = createGEP(getIntTy(8), base, {offset}, "");

  // Store Value val in the pointer returned by the GEP instruction
  createStore(val, ptr);
}

void mc2llvm::liftInst(MCInst &I) {
  debug() << "mcinst: " << I.getOpcode() << " = ";
  CurInst = &I;

  // the MCInst, then the same instruction as assembly text; both go to the
  // debug stream, which follows -o, rather than to stdout
  std::string sss;
  llvm::raw_string_ostream ss{sss};
  I.dump_pretty(ss, InstPrinter);
  ss << " = ";
  if (debugOut)
    InstPrinter->printInst(&I, 100, "", *STI.get(), ss);
  debug() << sss << std::endl;

  lift(I);
}

CallInst *mc2llvm::createUnknownInt(unsigned Width) {
  auto &decl = unknownIntDecls[Width];
  if (!decl) {
    // Source symbols are copied lazily. Reserve their names too, so a helper
    // cannot force a real external function or global to be renamed later.
    string baseName = "__backend_tv_unknown_i" + to_string(Width);
    string name = baseName;
    for (unsigned suffix = 0; srcFn->getParent()->getNamedValue(name) ||
                              LiftedModule->getNamedValue(name);
         ++suffix)
      name = baseName + "." + to_string(suffix);
    auto *Ty = FunctionType::get(getIntTy(Width), false);
    auto *F =
        Function::Create(Ty, GlobalValue::ExternalLinkage, name, LiftedModule);
    F->addRetAttr(Attribute::NoUndef);
    F->addFnAttr(Attribute::NoCallback);
    F->addFnAttr(Attribute::NoFree);
    F->addFnAttr(Attribute::NoSync);
    F->addFnAttr(Attribute::NoUnwind);
    F->addFnAttr(Attribute::WillReturn);
    // Each dynamic call must produce an independent value. A memory(none)
    // helper could be CSE'd or hoisted out of loops. Synthetic inaccessible
    // memory effects prevent this without interfering with register storage.
    F->setMemoryEffects(MemoryEffects::inaccessibleMemOnly());
    decl = F;
  }
  return CallInst::Create(cast<Function>(decl), {}, nextName(), LLVMBB);
}

// an arbitrary integer that is the same everywhere it's used, in the source
// (by lifted inline asm) and in the target: a choice that the architecture
// leaves to the implementation, but that an implementation makes only once.
// a freeze would instead be a new choice each time. uses with the same key
// get the same value.
//
// this makes a call to a placeholder, which liftFunc() replaces with an extra
// argument of both functions. unlike createUnknownInt()'s, these calls can be
// merged, moved, and deleted
CallInst *mc2llvm::createSharedInt(const string &key, unsigned width) {
  auto isOurs = [&](GlobalValue *gv) {
    auto *f = dyn_cast<Function>(gv);
    return f && f->hasFnAttribute(sharedIntAttr);
  };
  // lifted inline asm leaves its placeholders in the source module, and
  // sharing a name with those is fine
  string baseName = "__backend_tv_shared_" + key;
  string name = baseName;
  for (unsigned suffix = 0;; ++suffix) {
    auto *inSrc = srcFn->getParent()->getNamedValue(name);
    auto *inTgt = LiftedModule->getNamedValue(name);
    if ((!inSrc || isOurs(inSrc)) && (!inTgt || isOurs(inTgt)))
      break;
    name = baseName + "." + to_string(suffix);
  }
  auto *F = LiftedModule->getFunction(name);
  if (!F) {
    F = Function::Create(FunctionType::get(getIntTy(width), false),
                         GlobalValue::ExternalLinkage, name, LiftedModule);
    F->addRetAttr(Attribute::NoUndef);
    F->addFnAttr(Attribute::NoCallback);
    F->addFnAttr(Attribute::NoFree);
    F->addFnAttr(Attribute::NoSync);
    F->addFnAttr(Attribute::NoUnwind);
    F->addFnAttr(Attribute::WillReturn);
    F->addFnAttr(Attribute::Speculatable);
    F->setMemoryEffects(MemoryEffects::none());
    F->addFnAttr(sharedIntAttr, key);
  }
  assert(F->getReturnType() == getIntTy(width));
  return CallInst::Create(F, {}, nextName(), LLVMBB);
}

void mc2llvm::invalidateReg(unsigned Reg, unsigned Width) {
  auto F = createUnknownInt(Width);
  createStore(F, RegFile[Reg]);
}

// create the actual storage associated with a register -- all of its
// asm-level aliases will get redirected here
void mc2llvm::createRegStorage(unsigned Reg, unsigned Width,
                               const string &Name) {
  auto A = createAlloca(getIntTy(Width), getUnsignedIntConst(1, 64), Name);
  auto F = createUnknownInt(Width);
  createStore(F, A);
  RegFile[Reg] = A;
}

// branch targets, adr/adrp, literal loads and the like are only lifted when
// they refer to a label. a number there is an offset from an address the
// lifter does not know, and the CFG code would mistake it for a block
void mc2llvm::rejectNumericPCRelOperands() {
  for (auto &mbb : Str->MF.BBs) {
    for (auto &inst : mbb.getInstrs()) {
      auto opInfo = MCII->get(inst.getOpcode()).operands();
      auto n = min<size_t>(inst.getNumOperands(), opInfo.size());
      for (size_t i = 0; i < n; ++i) {
        if (opInfo[i].OperandType != MCOI::OPERAND_PCREL ||
            !inst.getOperand(i).isImm())
          continue;
        string text;
        raw_string_ostream os(text);
        InstPrinter->printInst(&inst, 0, "", *STI, os);
        replace(text.begin(), text.end(), '\t', ' ');
        string msg = "a numeric PC-relative operand is not supported, use a "
                     "label instead: " +
                     string(StringRef(text).trim());
        if (inlineAsmMode)
          asmError(msg);
        *out << "\nERROR: " << msg << "\n\n";
        out->flush();
        exit(-1);
      }
    }
  }
}

void mc2llvm::parseAssembly() {
  SrcMgr.AddNewSourceBuffer(std::move(MB), llvm::SMLoc());

  InstPrinter = Targ->createMCInstPrinter(TT, 0, *MAI.get(), *MCII.get(), *MRI);
  InstPrinter->setPrintImmHex(true);

  // the target's analysis, not the generic one: RISC-V only knows that
  // jal/jalr with rd = x0 are jumps or returns through its overrides
  IA.reset(Targ->createMCInstrAnalysis(MCII.get()));
  assert(IA && "target has no MCInstrAnalysis");

  auto *MCOFI = Targ->createMCObjectFileInfo(*MCCtx.get(), false);
  MCCtx->setObjectFileInfo(MCOFI);

  // the symbol that llc gives the function. an inline asm block has no
  // function symbol, and starts at its first label
  SmallString<64> funcSym;
  if (!inlineAsmMode)
    Mangler().getNameWithPrefix(funcSym, srcFn,
                                /*CannotUsePrivateLabel=*/false);
  Str = make_unique<MCStreamerWrapper>(*MCCtx.get(), *IA.get(), *MCII, lineMap,
                                       out, funcSym.str().str());
  Str->setUseAssemblerInfoForParsing(true);
  Str->inInlineAsm = inlineAsmMode;

  // the null target streamer, not the asm one: the asm streamer prints a
  // directive such as AArch64's .inst as text, while the null one emits
  // its bytes through Str, which rejects them in a code section
  Targ->createNullTargetStreamer(*Str.get());

  unique_ptr<MCAsmParser> Parser(
      createMCAsmParser(SrcMgr, *MCCtx.get(), *Str.get(), *MAI.get()));
  assert(Parser);

  unique_ptr<MCTargetAsmParser> TAP(
      Targ->createMCAsmParser(*STI.get(), *Parser, *MCII.get()));
  assert(TAP);
  Parser->setTargetParser(*TAP);

  if (Parser->Run(true)) {
    *out << "\nERROR: AsmParser failed\n";
    exit(-1);
  }

  rejectNumericPCRelOperands();
  Str->checkEntryBlock(branchInst());
  Str->generateSuccessors();
  if (!inlineAsmMode)
    findDispatches();
}

// create an LLVM basic block in liftedFn for each MC basic block
vector<pair<BasicBlock *, MCBasicBlock *>> mc2llvm::createBlocks() {
  vector<pair<BasicBlock *, MCBasicBlock *>> BBs;
  long insts = 0;
  for (auto &mbb : Str->MF.BBs) {
    for (auto &inst [[maybe_unused]] : mbb.getInstrs())
      ++insts;
    auto bb = BasicBlock::Create(Ctx, mbb.getName(), liftedFn);
    BBsByName[mbb.getName()] = bb;
    BBs.push_back(make_pair(bb, &mbb));
  }
  debug() << insts << " assembly instructions\n";
  out->flush();
  return BBs;
}

// end the current block with a call to an opaque function that nothing in
// the source can match, so the code verifies only where the source is UB.
// A bare unreachable would be unsound: the target is optimized before the
// comparison, and the optimizer could fold away the branch leading here.
// An llvm.trap would be unsound too, since it would match a trap in the
// source.
void mc2llvm::createUnmatchableCall() {
  auto *FT = FunctionType::get(Type::getVoidTy(Ctx), false);
  auto callee = LiftedModule->getOrInsertFunction(
      "__backend_tv_fell_off_function_end", FT);
  CallInst::Create(callee, {}, "", LLVMBB);
  createUnreachable();
}

// the MC basic blocks that control can reach from the function's entry,
// including through the jump tables that findDispatches() recognized
set<const MCBasicBlock *> mc2llvm::findReachableBlocks() {
  auto *entry = &Str->MF.BBs[0];
  set<const MCBasicBlock *> reachable{entry};
  vector<MCBasicBlock *> worklist{entry};
  while (!worklist.empty()) {
    auto *bb = worklist.back();
    worklist.pop_back();
    for (auto *succ : bb->getSuccs())
      if (reachable.insert(succ).second)
        worklist.push_back(succ);
  }
  return reachable;
}

// lift the instructions of one MC basic block into its LLVM block. a block
// that would need to fall through past the end of the code it belongs to
// gets an unreachable terminator and is added to fallthroughBlocks, for
// the caller to reject if it turns out to be reachable
void mc2llvm::liftBlock(BasicBlock *llvm_bb, MCBasicBlock *mc_bb,
                        set<BasicBlock *> &fallthroughBlocks) {
  LLVMBB = llvm_bb;
  MCBB = mc_bb;
  auto &mc_instrs = mc_bb->getInstrs();

  // A final conditional branch has no modeled destination for its untaken
  // path. A single successor must not make both outcomes take the branch.
  if (MCBB == &Str->MF.BBs.back() && !mc_instrs.empty() &&
      IA->isConditionalBranch(mc_instrs.back()))
    fallthroughBlocks.insert(LLVMBB);

  debug() << "entering new bb\n";

  for (auto &inst : mc_instrs) {
    // control has to stay inside an inline asm block and leave it at the
    // end. this is checked before the backend sees the instruction
    if (inlineAsmMode &&
        (IA->isCall(inst) || IA->isReturn(inst) || IA->isIndirectBranch(inst)))
      asmError("calls, returns, and indirect jumps are not supported");
    llvmInstNum = 0;
    debug() << asmInstNum << " : about to lift opcode " << inst.getOpcode()
            << " " << (string)InstPrinter->getOpcodeName(inst.getOpcode())
            << "\n";
    liftInst(inst);
    debug() << "    lifted\n";
    ++asmInstNum;
  }

  // machine code falls through but LLVM isn't allowed to
  if (!LLVMBB->hasTerminator()) {
    auto succs = MCBB->getSuccs().size();
    if (succs == 0 && !inlineAsmMode) {
      // Control runs off the end of the function, into whatever code
      // comes next.
      createUnmatchableCall();
    } else {
      // in inline asm, a block with no successor would end in a call,
      // return, indirect jump, or branch out of the asm, all of which have
      // already been rejected; a block with two ends in a conditional
      // branch, which is a terminator
      assert(succs == 1);
      auto *dst = getBBByName(MCBB->getSuccs()[0]->getName());
      createBranch(dst);
    }
  }
}

pair<BasicBlock *, BasicBlock *> mc2llvm::getBranchTargetsOperand(int op) {
  auto &jmp_tgt_op = CurInst->getOperand(op);
  assert(jmp_tgt_op.isExpr() && "expected expression");
  assert((jmp_tgt_op.getExpr()->getKind() == MCExpr::ExprKind::SymbolRef) &&
         "expected symbol ref as branch operand");
  const auto &SRE = cast<MCSymbolRefExpr>(*jmp_tgt_op.getExpr());
  StringRef name = SRE.getSymbol().getName();
  auto *taken = getBBByName(name);
  auto &succs = MCBB->getSuccs();
  assert(succs.size() == 1 || succs.size() == 2);
  const string *not_taken_name = nullptr;
  for (auto &succ : succs) {
    if (succ->getName() != name) {
      not_taken_name = &succ->getName();
      break;
    }
  }
  auto *not_taken = not_taken_name ? getBBByName(*not_taken_name) : taken;
  return {taken, not_taken};
}

// allocate stackBytes of stack, plus the incoming stack argument area, in
// LLVMBB. the memory comes from a custom allocator, which
// fixupOptimizedTgt() turns into an alloca once optimization is done
void mc2llvm::createStackMem() {
  auto i64 = getIntTy(64);
  auto *allocTy =
      FunctionType::get(PointerType::get(Ctx, 0), {i64, i64}, false);
  // a reserved name: the source module's own functions share this
  // namespace, and a source function called, say, myalloc used to clash
  myAlloc = Function::Create(allocTy, GlobalValue::ExternalLinkage, 0,
                             "__backend_tv_stack_alloc", LiftedModule);
  myAllocVH = WeakTrackingVH(myAlloc);
  myAlloc->addRetAttr(Attribute::NonNull);
  AttrBuilder B1(Ctx);
  B1.addAllocKindAttr(AllocFnKind::Alloc);
  B1.addAllocSizeAttr(0, {});
  B1.addAttribute(Attribute::WillReturn);
  myAlloc->addFnAttrs(B1);
  myAlloc->addParamAttr(1, Attribute::AllocAlign);
  myAlloc->addFnAttr("alloc-family", "backend-tv-alloc");
  stackSize = getUnsignedIntConst(stackBytes + incomingArgBytes, 64);

  stackMem = CallInst::Create(myAlloc, {stackSize, getUnsignedIntConst(16, 64)},
                              "stack", LLVMBB);
}

pair<Function *, Function *> mc2llvm::run() {
  auto [adjustedSrc, tgtFn] = liftAssembly();

  // both of these have to see the lifted code before it's optimized
  clobberStackAtCalls();
  protectMemoryAccesses();

  debug() << "\n\nabout to optimize lifted code:\n\n";
  debug() << moduleToString(LiftedModule) << std::endl;

  auto err = llvm_util::optimize_module(*LiftedModule, opts.optimizeTgt);
  if (!err.empty()) {
    *out << "\n\nERROR running LLVM optimizations:\n";
    *out << err << "\n";
    exit(-1);
  }

  // Keep general LLVM optimization before this fixup: it restores unknown
  // machine values as freeze poison, which LLVM could otherwise refine to zero.
  fixupOptimizedTgt(tgtFn);
  return {adjustedSrc, tgtFn};
}

pair<Function *, Function *> mc2llvm::liftAssembly() {
  checkSupport(srcFn);
  lifter::nameGlobals(srcFn->getParent());
  // inline asm in the target can push and pop without emitting CFI, so
  // the CFI frame depth doesn't account for it; note this before the
  // source's inline asm is rewritten away
  bool hasInlineAsm = false;
  for (auto &i : instructions(*srcFn))
    if (auto *cb = dyn_cast<CallBase>(&i); cb && cb->isInlineAsm())
      hasInlineAsm = true;
  // replace any inline asm in the source with lifted code; this has to
  // happen after the assembly was generated from the original source,
  // and after checkSupport(), which isn't meant to vet lifted code
  rewriteInlineAsm(srcFn);

  parseAssembly();

  // the code generator's frame size doesn't depend on there being CFI
  // that describes the whole frame, which there isn't once the CFA is
  // based on the frame pointer. when both are known, the CFI should never
  // describe a deeper frame; if it does, trust whichever is larger
  auto cfiDepth = frameDepthFromCFI();
  optional<uint64_t> depth = opts.codegenFrameBytes;
  if (depth) {
    debug() << "stack frame size from codegen: " << *depth << " bytes\n";
    if (cfiDepth && *cfiDepth > *depth) {
      debug() << "CFI describes a deeper frame (" << *cfiDepth
              << " bytes), using that\n";
      depth = cfiDepth;
    }
  } else if (cfiDepth) {
    depth = cfiDepth;
    debug() << "stack frame depth from CFI: " << *depth << " bytes\n";
  }

  if (depth) {
    stackBytes = alignTo(*depth, 16);
    if (hasInlineAsm) {
      auto scratch = max(fallbackStackBytes, inlineAsmStackBytes);
      stackBytes += scratch;
      debug() << "inline asm present, adding " << scratch
              << " bytes of stack\n";
    }
  } else {
    // The compiler's own frame still needs its fallback allowance in
    // addition to any scratch used below SP by inline asm.
    stackBytes = fallbackStackBytes + inlineAsmStackBytes;
    debug() << "can't determine stack frame depth, using " << stackBytes
            << " bytes\n";
    // when the depth is known, it already accounts for the allocas
    if (totalAllocas >= (long)stackBytes) {
      *out << "ERROR: Stack frame too large, consider increasing "
              "fallbackStackBytes\n\n";
      exit(-1);
    }
  }

  set<BasicBlock *> fallthroughBlocks;

  // we'll want this later
  vector<Type *> args{getIntTy(1)};
  FunctionType *assertTy = FunctionType::get(Type::getVoidTy(Ctx), args, false);
  assertDecl = Function::Create(assertTy, Function::ExternalLinkage,
                                "llvm.assert", LiftedModule);

  // create a fresh function. it doesn't get the source function's name,
  // because that name stands for the callee of a recursive call, which
  // Alive2 treats like any other unknown function. if the lifted code were
  // the definition of its own callee, LLVM could use facts about the callee
  // (say, that it never returns) that Alive2 has no way to justify
  auto liftedName = srcFn->getName().str() + ".lifted";
  while (srcFn->getParent()->getNamedValue(liftedName))
    liftedName += "_";
  liftedFn =
      Function::Create(srcFn->getFunctionType(), GlobalValue::ExternalLinkage,
                       0, liftedName, LiftedModule);
  liftedFn->copyAttributesFrom(srcFn);
  // A nofpclass violation makes an argument poison, lane by lane for a
  // vector. The machine code sees concrete bits, but the lifted code
  // reinterprets vector registers at other element widths, and there one
  // poison lane poisons its neighbors: rotating <2 x float> as an i64 (as
  // vror.vi does to swap the halves) poisons both. The source still has
  // the attribute, so dropping it here only makes the target more defined.
  for (unsigned i = 0; i < liftedFn->arg_size(); ++i)
    liftedFn->removeParamAttr(i, Attribute::NoFPClass);
  // The source function's memory effects don't describe the lifted code: it
  // calls the unknown-value helpers, and it accesses its own stack frame
  // through pointers materialized from SP with inttoptr. Alive2 can't tell
  // that such a physical pointer stays inside a local block, so anything
  // narrower than unknown() makes every stack access UB in the target.
  liftedFn->setMemoryEffects(MemoryEffects::unknown());
  liftedFn->removeFnAttr(Attribute::Speculatable);

  auto BBs = createBlocks();

  // default to adding instructions to the entry block
  LLVMBB = BBs[0].first;

  createStackMem();

  platformInit();

  debug() << "\n\nlifting assembly instructions to LLVM\n";

  // llc can emit dead code, at -O0 in particular. don't lift it: the
  // dataflow analyses don't visit it, so a jump table dispatch there would
  // be taken for an indirect tail call that the source doesn't have. if a
  // block is wrongly skipped, reaching it makes verification fail
  auto reachableMCBlocks = findReachableBlocks();
  for (auto &[llvm_bb, mc_bb] : BBs) {
    if (reachableMCBlocks.contains(mc_bb)) {
      liftBlock(llvm_bb, mc_bb, fallthroughBlocks);
    } else {
      debug() << "not lifting unreachable block " << mc_bb->getName() << "\n";
      LLVMBB = llvm_bb;
      createUnmatchableCall();
    }
  }

  // Labels after a return can leave unreachable trailing blocks. Use the
  // lifted CFG: generic MC instruction metadata does not recognize every
  // return encoding (e.g. RISC-V JALR zero, ra, 0).
  set<BasicBlock *> reachableBlocks;
  vector<BasicBlock *> worklist{&liftedFn->getEntryBlock()};
  while (!worklist.empty()) {
    auto *bb = worklist.back();
    worklist.pop_back();
    if (!reachableBlocks.insert(bb).second)
      continue;
    bool noReturn = false;
    for (auto &inst : *bb)
      if (auto *call = dyn_cast<CallBase>(&inst))
        noReturn |= call->doesNotReturn();
    if (noReturn)
      continue;
    if (fallthroughBlocks.contains(bb)) {
      *out << "\nERROR: Assembly falls through past the end of the function\n";
      exit(-1);
    }
    if (bb->getTerminator())
      for (auto *succ : successors(bb))
        worklist.push_back(succ);
  }
  debug() << asmInstNum << " assembly instructions\n";

  std::string sss;
  llvm::raw_string_ostream ss(sss);
  if (llvm::verifyModule(*LiftedModule, &ss)) {
    *out << sss << "\n\n";
    out->flush();
    *out << "\nERROR: Lifted module is broken, this should not happen\n";
    exit(-1);
  }

  // only now that the assembly has been lifted, since lifting finds source
  // instructions through the line map
  splitSinCos(srcFn);

  return make_pair(srcFn, liftedFn);
}

void mc2llvm::avoidArgMD(CallInst *ci, const string &str) {
  auto &Ctx = ci->getContext();
  auto val = MetadataAsValue::get(Ctx, MDString::get(Ctx, str));
  for (auto &arg : ci->args()) {
    if (arg.get() == val) {
      *out << "\nERROR: " << val->getNameOrAsOperand() << " not supported\n\n";
      exit(-1);
    }
  }
}

void mc2llvm::checkInstSupport(Instruction &i, set<Type *> &typeSet) {
  // a type and everything nested in it: a value of a struct type can be
  // loaded and stored whole, so its element types might never show up on
  // their own, yet the backend must still be able to handle them
  std::function<void(Type *)> addType = [&](Type *ty) {
    if (!typeSet.insert(ty).second)
      return;
    for (auto *sub : ty->subtypes())
      addType(sub);
  };
  addType(i.getType());
  for (auto &op : i.operands()) {
    // pointers outside address space 0 were rejected by backend-tv
    // before code generation
    addType(op.get()->getType());
  }
  if (i.isVolatile()) {
    *out << "\nERROR: volatiles not supported\n\n";
    exit(-1);
  }
  if (i.isAtomic()) {
    *out << "\nERROR: atomics not supported yet\n\n";
    exit(-1);
  }
  if (isa<VAArgInst>(&i)) {
    *out << "\nERROR: va_arg instructions not supported\n\n";
    exit(-1);
  }
  if (auto *ai = dyn_cast<AllocaInst>(&i)) {
    if (!ai->isStaticAlloca()) {
      *out << "\nERROR: only static allocas supported for now\n\n";
      exit(-1);
    }
    auto allocSize = ai->getAllocationSize(DL);
    if (allocSize && allocSize->isScalable()) {
      *out << "\nERROR: scalable allocas not supported\n\n";
      exit(-1);
    }
    if (allocSize)
      totalAllocas += allocSize->getFixedValue();
  }
  if (auto *cb = dyn_cast<CallBase>(&i)) {
    // An operand bundle changes what a call does, and the lifter ignores
    // bundles, so a call carrying one cannot be verified -- kcfi, for
    // instance, has the backend emit a type check and a trap table that we
    // would otherwise choke on much later, while parsing the assembly.
    // Bundles on llvm.assume are the exception: they only carry facts about
    // values, and are already modeled.
    if (cb->hasOperandBundles() && cb->getIntrinsicID() != Intrinsic::assume) {
      for (unsigned idx = 0, n = cb->getNumOperandBundles(); idx != n; ++idx) {
        auto tag = cb->getOperandBundleAt(idx).getTagName();
        // Grandfathered: these are ignored today and the comparison does
        // verify, so rejecting them here would lose coverage we already have.
        if (tag == "deactivation-symbol")
          continue;
        *out << "\nERROR: the \"" << (string)tag
             << "\" operand bundle is not supported\n\n";
        exit(-1);
      }
    }
  }
  if (auto *ci = dyn_cast<CallInst>(&i)) {

    // non-null as a callsite attribute is problematic for us and we
    // don't think it happens much, just get rid of it
    ci->removeRetAttr(Attribute::NonNull);
    ci->removeRetAttr(Attribute::NoAlias);

    // either the call or the callee's declaration can have this, and an
    // indirect call has no declaration
    for (unsigned i = 0, n = ci->arg_size(); i != n; ++i) {
      if (ci->isByValArgument(i)) {
        *out << "\nERROR: we don't support the byval parameter attribute "
                "yet\n\n";
        exit(-1);
      }
    }

    if (auto callee = ci->getCalledFunction()) {
      checkCallingConv(callee->getCallingConv());

      if (callee->isIntrinsic()) {
        const auto &name = callee->getName();
        if (callee->isConstrainedFPIntrinsic() ||
            name.contains("llvm.fptrunc.round")) {
          // FIXME we should be able to support these, except round.dynamic
          avoidArgMD(ci, "round.dynamic");
          avoidArgMD(ci, "round.downward");
          avoidArgMD(ci, "round.upward");
          avoidArgMD(ci, "round.towardzero");
          avoidArgMD(ci, "round.tonearestaway");
          // with these, FP exceptions (status flags and traps) are
          // observable, but neither Alive2 nor the lifters model them, so
          // a miscompile that only changes which exceptions are raised
          // would go unnoticed. only fpexcept.ignore is accepted
          avoidArgMD(ci, "fpexcept.strict");
          avoidArgMD(ci, "fpexcept.maytrap");
        }
      } else {
        for (auto arg = callee->arg_begin(); arg != callee->arg_end(); ++arg)
          checkCalleeArgSupport(arg->getType());
      }

      auto name = (string)callee->getName();

      if (name != "llvm.fake.use" && callee->isVarArg()) {
        *out << "\nERROR: varargs not supported\n\n";
        exit(-1);
      }

      if (name.find("llvm.memcpy.element.unordered.atomic") != string::npos) {
        *out << "\nERROR: atomic intrinsics not supported\n\n";
        exit(-1);
      }

      // hwasan has the backend outline its check into a second function in
      // the emitted assembly, which our block and successor bookkeeping is
      // not set up to read.
      if (name.find("llvm.hwasan") != string::npos) {
        *out << "\nERROR: llvm.hwasan intrinsics not supported\n\n";
        exit(-1);
      }

      // Alive2 only models llvm.trap: these two are unknown calls to it, so
      // nothing lifted from them could ever be proved correct. debugtrap is
      // also resumable, unlike the trap we lift a breakpoint to
      if (callee->getIntrinsicID() == Intrinsic::debugtrap ||
          callee->getIntrinsicID() == Intrinsic::ubsantrap) {
        *out << "\nERROR: " << name << " not supported\n\n";
        exit(-1);
      }

      if (name.find("llvm.objc") != string::npos) {
        *out << "\nERROR: llvm.objc intrinsics not supported\n\n";
        exit(-1);
      }

      if (name.find("llvm.thread") != string::npos) {
        *out << "\nERROR: llvm.thread intrinsics not supported\n\n";
        exit(-1);
      }
    } else {
      // indirect call or signature mismatch
      auto co = ci->getCalledOperand();
      assert(co);
      if (auto cf = dyn_cast<Function>(co)) {
        if (cf->isVarArg()) {
          *out << "\nERROR: varargs not supported\n\n";
          exit(-1);
        }
      } else {
        // a true indirect call, with no declaration to vet; the call
        // site's signature and convention are what the assembly had to
        // follow (LangRef makes a call whose convention differs from its
        // callee's UB). the lifter marshals only a signature's fixed
        // arguments, so a variadic call would be misread, not verified
        if (ci->getFunctionType()->isVarArg()) {
          *out << "\nERROR: varargs not supported\n\n";
          exit(-1);
        }
        checkCallingConv(ci->getCallingConv());
      }
    }
  }
}

// an LLVM type as text, for error messages
static string typeToString(Type *ty) {
  string str;
  raw_string_ostream ss(str);
  ty->print(ss);
  return str;
}

void mc2llvm::checkSupport(Function *srcFn) {
  checkCallingConv(srcFn->getCallingConv());

  // the lifters assume the default floating-point environment: subnormals
  // are kept (AArch64 FPCR.FZ and FPCR.FZ16 clear; RV64 has no flushing at
  // all). a function that says it runs with subnormals flushed, or with an
  // unknown ("dynamic") mode, would be checked against a machine other than
  // the one it is meant to run on, so reject it. the rounding mode needs no
  // check here: constrained intrinsics with a mode other than
  // round.tonearest are rejected in the source, and the code that would
  // change the mode at run time (MSR FPCR, a write to frm or fcsr) is
  // rejected by the lifters
  if (srcFn->getDenormalFPEnv() !=
      DenormalFPEnv{DenormalMode::getIEEE(), DenormalMode::getIEEE()}) {
    *out << "\nERROR: only the IEEE denormal mode is supported (the lifter "
            "assumes subnormals are not flushed)\n\n";
    exit(-1);
  }
  checkCodegenSupport(srcFn);
  if (srcFn->getLinkage() ==
      GlobalValue::LinkageTypes::AvailableExternallyLinkage) {
    *out << "\nERROR: function has externally_available linkage type and won't "
            "be codegenned\n\n";
    exit(-1);
  }

  if (srcFn->hasPersonalityFn()) {
    *out << "\nERROR: personality functions not supported\n\n";
    exit(-1);
  }

  // walk the whole signature at once: where an argument lands depends on
  // what the arguments before it consumed, and on this target's return
  // convention. see backend_tv/abi.h
  auto CC = newCC(srcFn->getReturnType());

  for (auto &arg : srcFn->args()) {
    // backend-specific checks go here
    checkArgSupport(arg);

    // rest of this code is checks that apply to all supported backends
    if (arg.hasByValAttr()) {
      *out << "\nERROR: we don't support the byval parameter attribute yet\n\n";
      exit(-1);
    }
    auto *ty = arg.getType();
    if (ty->isStructTy()) {
      *out << "\nERROR: we don't support structures in arguments yet\n\n";
      exit(-1);
    }
    if (ty->isArrayTy()) {
      *out << "\nERROR: we don't support arrays in arguments yet\n\n";
      exit(-1);
    }
    // whether we can pass it is up to the calling convention model: an
    // integer wider than one register travels in several, and we can place
    // it as long as every limb lands in a register. a vector's size need
    // not be a plain number, so name it by its type instead
    auto loc = CC.assignArg(ty);
    if (!canPlace(loc)) {
      *out << "\nERROR: Unsupported function argument: a ";
      if (ty->isVectorTy())
        *out << typeToString(ty);
      else
        *out << DL.getTypeSizeInBits(ty) << "-bit value";
      *out << " would be passed at " << toString(loc)
           << ", which we don't support yet\n\n";
      exit(-1);
    }
  }
  incomingArgBytes = CC.stackArgBytes();

  // a non-vector return is checked against the calling convention model
  // below, once everything else has been
  auto *retTy = srcFn->getReturnType();
  checkRetSupport(retTy);
  if (retTy->isVectorTy() && !canPlace(CC.retLoc())) {
    *out << "\nERROR: Unsupported Function Return: a " << typeToString(retTy)
         << " would be returned at " << toString(CC.retLoc())
         << ", which we don't support yet\n\n";
    exit(-1);
  }

  if (retTy->isStructTy()) {
    *out << "\nERROR: we don't support structures in return values yet\n\n";
    exit(-1);
  }
  if (retTy->isArrayTy()) {
    *out << "\nERROR: we don't support arrays in return values yet\n\n";
    exit(-1);
  }
  if (!(retTy->isIntegerTy() || retTy->isVectorTy() || retTy->isPointerTy() ||
        retTy->isVoidTy() || retTy->isFloatingPointTy())) {
    *out << "\nERROR: Unsupported Function Return Type: Only int, ptr, vec, "
            "float, and void supported for now\n\n";
    exit(-1);
  }
  set<Type *> typeSet;
  unsigned llvmInstCount = 0;

  totalAllocas = 0;
  for (auto &bb : *srcFn) {
    for (auto &i : bb) {
      checkInstSupport(i, typeSet);
      ++llvmInstCount;
    }
  }
  // the signature's types too: an argument that no instruction uses still
  // has to be read from where the calling convention put it
  for (auto &arg : srcFn->args())
    typeSet.insert(arg.getType());
  typeSet.insert(srcFn->getReturnType());
  for (auto ty : typeSet)
    checkTypeSupport(ty);

  if (!retTy->isVectorTy() && !canPlace(CC.retLoc())) {
    *out << "\nERROR: Unsupported Function Return: a "
         << DL.getTypeSizeInBits(retTy) << "-bit value would be returned at "
         << toString(CC.retLoc()) << ", which we don't support yet\n\n";
    exit(-1);
  }

  debug() << llvmInstCount << " LLVM instructions in source function\n";
}

// Alive2 doesn't model llvm.sincos, and src and tgt can disagree about
// whether sin and cos of a value are fused into it: InstCombine fuses them
// in the optimized target, while src has whatever form it was given. LangRef
// defines llvm.sincos as calling both llvm.sin and llvm.cos, so split every
// one into the two calls, on both sides, and Alive2 can match them up.
// lineMap entries that named a split call name its llvm.sin now.
void mc2llvm::splitSinCos(Function *fn) {
  for (auto &i : make_early_inc_range(instructions(*fn))) {
    auto *ii = dyn_cast<IntrinsicInst>(&i);
    if (!ii || ii->getIntrinsicID() != Intrinsic::sincos)
      continue;
    IRBuilder<> B(ii);
    auto *x = ii->getArgOperand(0);
    Value *res = PoisonValue::get(ii->getType());
    Instruction *sinCall{nullptr};
    unsigned idx = 0;
    for (auto id : {Intrinsic::sin, Intrinsic::cos}) {
      auto *call = cast<Instruction>(B.CreateUnaryIntrinsic(id, x, ii));
      call->copyMetadata(*ii, {LLVMContext::MD_fpmath, LLVMContext::MD_dbg});
      if (!sinCall)
        sinCall = call;
      res = B.CreateInsertValue(res, call, idx++);
    }
    for (auto &[line, inst] : lineMap)
      if (inst == ii)
        inst = sinCall;
    ii->replaceAllUsesWith(res);
    ii->eraseFromParent();
  }
}

void mc2llvm::fixupOptimizedTgt(Function *tgt) {
  // undo protectMemoryAccesses(). the source has no volatile accesses, so
  // every one that's here is ours
  for (auto &i : instructions(*tgt)) {
    if (auto *load = dyn_cast<LoadInst>(&i))
      load->setVolatile(false);
    else if (auto *store = dyn_cast<StoreInst>(&i))
      store->setVolatile(false);
  }

  // InstCombine fuses llvm.sin and llvm.cos of the same value into
  // llvm.sincos, which src -- not optimized -- may not do; see splitSinCos()
  splitSinCos(tgt);

  // Freeze poison is a defined but arbitrary machine value. LLVM may refine
  // it to zero, so we hide it behind opaque calls until optimization is done.
  // Restore one freeze per surviving call, preserving its dynamic placement
  // and sharing its result between all uses. Track helpers by identity, not
  // name, so source functions cannot be mistaken for our placeholders.
  for (auto &[Width, decl] : unknownIntDecls) {
    if (!decl)
      continue;
    auto *F = cast<Function>(decl);
    while (!F->use_empty()) {
      auto *ci = cast<CallInst>(*F->user_begin());
      assert(ci->getCalledFunction() == F && ci->getFunction() == tgt);
      if (!ci->use_empty()) {
        auto *freeze = new FreezeInst(PoisonValue::get(ci->getType()), "",
                                      ci->getIterator());
        freeze->takeName(ci);
        ci->replaceAllUsesWith(freeze);
      }
      ci->eraseFromParent();
    }
    F->eraseFromParent();
  }
  unknownIntDecls.clear();

  for (auto &[width, decl] : integerABICheckDecls) {
    if (!decl)
      continue;
    auto *fn = cast<Function>(decl);
    while (!fn->use_empty()) {
      auto *ci = cast<CallInst>(*fn->user_begin());
      assert(ci->getCalledFunction() == fn && ci->getFunction() == tgt);
      auto *value = SelectInst::Create(
          ci->getArgOperand(1), ci->getArgOperand(0),
          PoisonValue::get(ci->getType()), "", ci->getIterator());
      value->takeName(ci);
      ci->replaceAllUsesWith(value);
      ci->eraseFromParent();
    }
    fn->eraseFromParent();
  }
  integerABICheckDecls.clear();

  /*
   * these attributes can be soundly removed, and a good thing too
   * since they cause spurious TV failures in ASM memory mode
   */
  for (auto arg = tgt->arg_begin(); arg != tgt->arg_end(); ++arg) {
    arg->removeAttr(llvm::Attribute::Captures);
    arg->removeAttr(llvm::Attribute::ReadNone);
    arg->removeAttr(llvm::Attribute::ReadOnly);
    arg->removeAttr(llvm::Attribute::WriteOnly);
    // As of July 2025, Alive2 is giving false alarms relating to initializes
    arg->removeAttr(llvm::Attribute::Initializes);
  }

  /*
   * LLVM optimized this function while its stack lived in memory
   * returned by __backend_tv_stack_alloc(), so it could mark calls "tail"
   * even when they touch the stack. below, we turn that allocation
   * back into an alloca, at which point a "tail" marker on any call
   * reaching the stack means UB. dropping "tail" is always sound, so
   * just get rid of all of them.
   */
  for (auto &bb : *tgt) {
    for (auto &i : bb) {
      if (auto *ci = dyn_cast<CallInst>(&i);
          ci && ci->getTailCallKind() != CallInst::TCK_MustTail)
        ci->setTailCallKind(CallInst::TCK_None);
    }
  }

  /*
   * when we originally generated the target function, we allocated
   * its stack memory using a custom allocation function; this is to
   * keep LLVM from making unwarranted assumptions about that memory
   * and optimizing it in undesirable ways. however, Alive doesn't
   * want to see the custom allocator. so, here, before passing target
   * to Alive, we replace it with a regular old alloc
   */
  if (!myAllocVH) {
    return; // the stack allocation was optimized out
  }

  myAlloc = dyn_cast<Function>(myAllocVH);
  Instruction *myAllocCall{nullptr};
  for (auto &bb : *tgt) {
    for (auto &i : bb) {
      if (auto *ci = dyn_cast<CallInst>(&i)) {
        if (auto callee = ci->getCalledFunction()) {
          if (callee == myAlloc) {
            IRBuilder<> B(&i);
            auto *i8Ty = Type::getInt8Ty(ci->getContext());
            auto *alloca = B.CreateAlloca(i8Ty, 0, stackSize, "stack");
            alloca->setAlignment(Align(16));
            i.replaceAllUsesWith(alloca);
            assert(myAllocCall == nullptr);
            myAllocCall = &i;
          }
        }
      }
    }
  }
  if (myAllocCall)
    myAllocCall->eraseFromParent();
}

optional<uint64_t> mc2llvm::frameDepthFromCFI() {
  using Ev = MCStreamerWrapper::CFIEvent;
  if (Str->numCFIStartProcs != 1)
    return nullopt;
  int64_t sp = MRI->getDwarfRegNum(stackPointerReg(), true);
  int64_t fp = MRI->getDwarfRegNum(framePointerReg(), true);

  // The CFA is the value SP had at the call site, so on entry it is
  // sp + 0. Whenever the rule is sp + N, the frame is N bytes deep. A
  // rule based on some other register is skipped -- RISC-V's stack
  // probing loop briefly uses t1, and the next rule is sp-based again --
  // except the frame pointer: once the CFA is fp-based, SP can move
  // without further CFI.
  struct Rule {
    int64_t reg, offset;
    bool fromExpr;
  };
  Rule cur{sp, 0, false};
  vector<Rule> saved;
  int64_t maxDepth = 0;
  for (auto &e : Str->CFIEvents) {
    switch (e.kind) {
    case Ev::DefCfa:
      cur = {e.reg, e.offset, false};
      break;
    case Ev::DefCfaOffset:
    case Ev::AdjustCfaOffset:
    case Ev::DefCfaRegister:
      // these modify a register + offset rule, not an expression
      if (cur.fromExpr)
        return nullopt;
      if (e.kind == Ev::DefCfaOffset)
        cur.offset = e.offset;
      else if (e.kind == Ev::AdjustCfaOffset)
        cur.offset += e.offset;
      else
        cur.reg = e.reg;
      break;
    case Ev::RememberState:
      saved.push_back(cur);
      break;
    case Ev::RestoreState:
      // the assembler rejects an unmatched .cfi_restore_state
      assert(!saved.empty());
      cur = saved.back();
      saved.pop_back();
      break;
    case Ev::Escape: {
      auto *p = (const uint8_t *)e.bytes.data();
      auto *end = p + e.bytes.size();
      // the assembler rejects a .cfi_escape without bytes
      assert(p != end);
      uint8_t op = *p++;
      // these say where a register was saved, not where the CFA is
      if (op == dwarf::DW_CFA_expression || op == dwarf::DW_CFA_val_expression)
        continue;
      if (op != dwarf::DW_CFA_def_cfa_expression)
        return nullopt;
      unsigned n;
      const char *err = nullptr;
      uint64_t len = decodeULEB128(p, &n, end, &err);
      if (err || len != (uint64_t)(end - (p + n)))
        return nullopt;
      p += n;
      auto rule = decodeCFAExpression(StringRef((const char *)p, len));
      if (!rule)
        return nullopt;
      cur = {rule->first, rule->second, true};
      break;
    }
    case Ev::Unsupported:
      return nullopt;
    }
    if (cur.reg == fp)
      return nullopt;
    if (cur.reg == sp)
      maxDepth = max(maxDepth, cur.offset);
  }
  return maxDepth;
}
