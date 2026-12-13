#include "llvm/IR/IRBuilder.h"
#include "llvm/BinaryFormat/Dwarf.h"
#include "llvm/IR/CFG.h"
#include "llvm/IR/InstIterator.h"
#include "llvm/Support/LEB128.h"
#include "llvm/MC/MCAsmInfo.h"
#include "llvm/MC/MCSymbol.h"
#include "llvm/Support/ModRef.h"

#include "backend_tv/lifter.h"
#include "backend_tv/mc2llvm.h"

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

Constant *mc2llvm::lazyAddGlobal(string newGlobal) {
  debug() << "  lazyAddGlobal '" << newGlobal << "'\n";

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

  // is the global the address of a function?
  if (newGlobal == liftedFn->getName()) {
    // pointer to the function we're lifting into is a special case
    debug() << "  yay it's me!\n";
    return liftedFn;
  }
  for (auto &f : *srcFn->getParent()) {
    auto name = f.getName();
    if (name != newGlobal)
      continue;
    debug() << "  creating function '" << newGlobal << "'\n";
    return copyFunctionToTarget(&f, newGlobal);
  }

  // the stack protector's failure handler. doDirectCall() lifts calls
  // to it as llvm.trap, but the symbol itself still needs a value. this
  // comes after the loop above so that a src declaration, if there is
  // one, is used instead
  if (newGlobal == "__stack_chk_fail") {
    auto *fn = Function::Create(FunctionType::get(Type::getVoidTy(Ctx), false),
                                GlobalValue::ExternalLinkage, newGlobal,
                                LiftedModule);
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
    auto size = g.data.size();
    debug() << "  section = " << g.section << "\n";

    vector<Type *> tys;
    vector<Constant *> vals;
    for (unsigned i = 0; i < size; ++i) {
      auto &data = g.data[i];
      if (holds_alternative<char>(data)) {
        tys.push_back(getIntTy(8));
        vals.push_back(ConstantInt::get(getIntTy(8), (uint8_t)get<char>(data)));
      } else if (holds_alternative<OffsetSym>(data)) {
        auto s = get<OffsetSym>(data);
        debug() << "  it's a symbol named " << s.sym << "\n";
        auto res = LLVMglobals.find(s.sym);
        Constant *con;
        if (res == LLVMglobals.end()) {
          // ok, this global hasn't been lifted yet. but it might
          // already be in the deferred queue, in which case we can
          // use its dummy version.
          bool found = false;
          for (auto [name, _con] : deferredGlobs) {
            if (name == s.sym) {
              found = true;
              con = _con;
              break;
            }
          }
          if (!found) {
            debug() << "  breaking recursive loop by deferring " << s.sym << "\n";
            auto *dummy =
                new GlobalVariable(*LiftedModule, getIntTy(8), false,
                                   GlobalValue::LinkageTypes::ExternalLinkage,
                                   nullptr, s.sym + "_tmp");
            deferredGlobs.push_back({.name = demangle(s.sym), .val = dummy});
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
      } else {
        assert(false);
      }
    }
    auto *ty = StructType::create(tys);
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
  for (auto &srcFnGlobal : srcFn->getParent()->globals()) {
    if (!srcFnGlobal.isDeclaration())
      continue;
    string name{srcFnGlobal.getName()};
    if (name != newGlobal)
      continue;
    debug() << "creating declaration for global variable " << name << "\n";
    debug() << "  linkage = " << srcFnGlobal.getLinkage() << "\n";
    auto *glob = new GlobalVariable(*LiftedModule, srcFnGlobal.getValueType(),
                                    srcFnGlobal.isConstant(),
                                    GlobalValue::LinkageTypes::ExternalLinkage,
                                    /*initializer=*/nullptr, name);
    glob->setAlignment(srcFnGlobal.getAlign());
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
      auto newF = Function::Create(got->second,
                                   GlobalValue::LinkageTypes::ExternalLinkage,
                                   newGlobal, LiftedModule);
      return newF;
    }
  }

  *out << "ERROR: global symbol '" << newGlobal << "' not found\n";
  exit(-1);
}

Constant *mc2llvm::lookupGlobal(const string &nm) {
  auto name = demangle(nm);
  debug() << "lookupGlobal '" << name << "'\n";

  auto glob = LLVMglobals.find(name);
  if (glob != LLVMglobals.end())
    return glob->second;

  if (inlineAsmMode) {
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
    auto g2 = lazyAddGlobal(def.name);
    def.val->replaceAllUsesWith(g2);
    def.val->eraseFromParent();
    LLVMglobals[def.name] = g2;
  }

  return g;
}

Value *mc2llvm::getMaskByType(Type *llvm_ty) {
  assert((llvm_ty->isIntegerTy() || llvm_ty->isVectorTy()) &&
         "getMaskByType only handles integer or vector type right now\n");
  Value *mask_value;

  if (llvm_ty->isIntegerTy()) {
    auto W = llvm_ty->getIntegerBitWidth();
    mask_value = getUnsignedIntConst(W - 1, W);
  } else if (llvm_ty->isVectorTy()) {
    VectorType *shift_value_type = ((VectorType *)llvm_ty);
    auto W_element = shift_value_type->getScalarSizeInBits();
    auto numElements = shift_value_type->getElementCount().getFixedValue();
    vector<Constant *> widths;

    // Push numElements x (W_element-1)'s to the vector widths
    for (unsigned i = 0; i < numElements; i++) {
      widths.push_back(
          ConstantInt::get(Ctx, llvm::APInt(W_element, W_element - 1)));
    }

    // Get a ConstantVector of the widths
    mask_value = getVectorConst(widths);
  } else {
    *out << "ERROR: getMaskByType encountered unhandled/unknown type\n";
    exit(-1);
  }

  return mask_value;
}

string mc2llvm::demangle(const string &name) {
  assert(name != "");
  if (name.rfind(".L.", 0) == 0) {
    // the assembler has mangled local symbols, which start with a
    // dot, by prefixing them with ".L"; here we demangle
    return name.substr(2);
  } else {
    return name;
  }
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
  res.name = demangle(sr->getSymbol().getName().str());
  return res;
}

pair<Value *, uint16_t> mc2llvm::getExprVar(const MCExpr *expr) {
  auto sym = decodeSymbolOperand(expr);
  debug() << "getExprVar = " << sym.name << " + " << sym.offset << "\n";

  Value *globalVar = lookupGlobal(sym.name);
  if (!globalVar) {
    *out << "\nERROR: global '" << sym.name << "' not found\n\n";
    exit(-1);
  }
  if (sym.offset != 0)
    globalVar = createGEP(getIntTy(8), globalVar,
                          {getSignedIntConst(sym.offset, 64)}, nextName());
  return make_pair(globalVar, sym.specifier);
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
  unsigned w = numElts * eltSize;
  assert(w == 64 || w == 128);
  assert(getBitWidth(v) == eltSize);
  Value *res = getUndefVec(numElts, eltSize);
  for (unsigned i = 0; i < numElts; i++)
    res = createInsertElement(res, v, i);
  return res;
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
                              LiftedModule->getNamedValue(name); ++suffix)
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

void mc2llvm::doDirectCall() {
  debug() << "in doDirectCall\n";

  auto &op0 = CurInst->getOperand(0);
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

  debug() << "lifting a direct call, callee is: '" << calleeName << "'\n";
  // Not necessarily a function: src can do `call void @g0()' where @g0 is a
  // global variable, which is a call through a constant pointer. Handled
  // below, alongside the signature choice.
  auto *callee = dyn_cast<Function>(expr);

  if (false && callee == liftedFn) {
    *out << "Recursion currently not supported\n\n";
    exit(-1);
  }

  auto *llvmCI = findSourceCall(expr);
  auto *fnTy = directCallType(*llvmCI, expr);
  if (fnTy->isVarArg()) {
    *out << "\nERROR: varargs not supported\n\n";
    exit(-1);
  }
  FunctionCallee FC{fnTy, expr};
  doCall(FC, llvmCI, calleeName);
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
FunctionType *mc2llvm::directCallType(const CallInst &CI,
                                      const Value *callee) {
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
  auto *fn = Function::Create(fnTy, GlobalValue::InternalLinkage, name,
                              LiftedModule);
  fn->addFnAttr(Attribute::AlwaysInline);
  auto *bb = BasicBlock::Create(Ctx, "", fn);
  IRBuilder<> B(bb);
  auto *x = fn->getArg(0);
  B.CreateAlignedStore(B.CreateUnaryIntrinsic(Intrinsic::sin, x),
                       fn->getArg(1), Align(1));
  B.CreateAlignedStore(B.CreateUnaryIntrinsic(Intrinsic::cos, x),
                       fn->getArg(2), Align(1));
  B.CreateRetVoid();
  return fn;
}

namespace {

// Whether lifting a call from a or from b would come out the same: the
// lifters read only these facts from the source call. Anything that
// doDirectCall(), the targets' doIndirectCall(), doCall(), or marshallArgs()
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
      CI && !CI->isInlineAsm() && matches(*CI))
    return CI;

  // Otherwise, every source call the assembly call could have come from. For
  // a direct call that includes indirect source calls, since the backend
  // can fold a call through a known pointer into a direct one. For an
  // indirect call it includes direct calls, which the backend calls through
  // the GOT in some configurations; we can't tell those apart, so finding
  // one is an error. Intrinsics that the backend turns into libcalls call
  // them directly. The __backend_tv_ helpers come from source-side inline
  // asm that has been lifted, and the assembly can't call them.
  auto candidate = [&](const CallInst &CI) {
    if (CI.isInlineAsm())
      return false;
    auto *fn = CI.getCalledFunction();
    if (indirect)
      return !fn || !(fn->isIntrinsic() || fn->getName().starts_with(
                                                    "__backend_tv_"));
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
  PrevInst = CurInst;
  CurInst = &I;

  std::string sss;
  llvm::raw_string_ostream ss{sss};
  I.dump_pretty(ss, InstPrinter);
  debug() << sss << " = " << std::flush;
  if (debugOut) {
    InstPrinter->printInst(&I, 100, "", *STI.get(), outs());
    outs().flush();
  }
  debug() << std::endl;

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
                              LiftedModule->getNamedValue(name); ++suffix)
      name = baseName + "." + to_string(suffix);
    auto *Ty = FunctionType::get(getIntTy(Width), false);
    auto *F = Function::Create(Ty, GlobalValue::ExternalLinkage, name,
                              LiftedModule);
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

  InstPrinter =
      Targ->createMCInstPrinter(DefaultTT, 0, *MAI.get(), *MCII.get(), *MRI);
  InstPrinter->setPrintImmHex(true);

  // the target's analysis, not the generic one: RISC-V only knows that
  // jal/jalr with rd = x0 are jumps or returns through its overrides
  IA.reset(Targ->createMCInstrAnalysis(MCII.get()));
  assert(IA && "target has no MCInstrAnalysis");

  auto *MCOFI = Targ->createMCObjectFileInfo(*MCCtx.get(), false);
  MCCtx->setObjectFileInfo(MCOFI);

  Str = make_unique<MCStreamerWrapper>(*MCCtx.get(), *IA.get(), lineMap, out);
  Str->setUseAssemblerInfoForParsing(true);
  Str->rejectDataInCode = inlineAsmMode;

  raw_ostream &OSRef = nulls();
  formatted_raw_ostream FOSRef(OSRef);
  Targ->createAsmTargetStreamer(*Str.get(), FOSRef, InstPrinter);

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
}

// create an LLVM basic block in liftedFn for each MC basic block
vector<pair<BasicBlock *, MCBasicBlock *>> mc2llvm::createBlocks() {
  vector<pair<BasicBlock *, MCBasicBlock *>> BBs;
  long insts = 0;
  for (auto &mbb : Str->MF.BBs) {
    for (auto &inst [[maybe_unused]] : mbb.getInstrs())
      ++insts;
    auto bb = BasicBlock::Create(Ctx, mbb.getName(), liftedFn);
    BBs.push_back(make_pair(bb, &mbb));
  }
  debug() << insts << " assembly instructions\n";
  out->flush();
  return BBs;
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
    // end. this is checked before the backend sees the instruction, so it
    // covers every path that lifts it (ASLP included, on AArch64)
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
    if (succs == 0) {
      // Supply a terminator for now, but reject any reachable fallthrough
      // before optimization could exploit this unreachable.
      fallthroughBlocks.insert(LLVMBB);
      createUnreachable();
    } else if (succs == 1) {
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

// allocate stackBytes of stack, plus the stack slots, in LLVMBB. the
// memory comes from a custom allocator, which fixupOptimizedTgt() turns
// into an alloca once optimization is done
void mc2llvm::createStackMem() {
  auto i64 = getIntTy(64);
  auto *allocTy =
      FunctionType::get(PointerType::get(Ctx, 0), {i64, i64}, false);
  myAlloc = Function::Create(allocTy, GlobalValue::ExternalLinkage, 0,
                             "myalloc", LiftedModule);
  myAllocVH = WeakTrackingVH(myAlloc);
  myAlloc->addRetAttr(Attribute::NonNull);
  AttrBuilder B1(Ctx);
  B1.addAllocKindAttr(AllocFnKind::Alloc);
  B1.addAllocSizeAttr(0, {});
  B1.addAttribute(Attribute::WillReturn);
  myAlloc->addFnAttrs(B1);
  myAlloc->addParamAttr(1, Attribute::AllocAlign);
  myAlloc->addFnAttr("alloc-family", "backend-tv-alloc");
  stackSize = getUnsignedIntConst(stackBytes + (8 * numStackSlots), 64);

  stackMem = CallInst::Create(myAlloc, {stackSize, getUnsignedIntConst(16, 64)},
                              "stack", LLVMBB);
}

pair<Function *, Function *> mc2llvm::run() {
  checkSupport(srcFn);
  nameGlobals(srcFn->getParent());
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
  srcFn = adjustSrc(srcFn);

  parseAssembly();

  // the code generator's frame size doesn't depend on there being CFI
  // that describes the whole frame, which there isn't once the CFA is
  // based on the frame pointer. when both are known, the CFI should never
  // describe a deeper frame; if it does, trust whichever is larger
  auto cfiDepth = frameDepthFromCFI();
  optional<uint64_t> depth = codegenFrameBytes;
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
    debug() << "can't determine stack frame depth, using "
            << stackBytes << " bytes\n";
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

  // create a fresh function
  liftedFn =
      Function::Create(srcFn->getFunctionType(), GlobalValue::ExternalLinkage,
                       0, srcFn->getName(), LiftedModule);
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

  for (auto &[llvm_bb, mc_bb] : BBs)
    liftBlock(llvm_bb, mc_bb, fallthroughBlocks);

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

  debug() << "encoding counts: ";
  for (auto &[enc, count] : encodingCounts) {
    debug() << enc << '=' << count << ',';
  }
  debug() << '\n';

  // enabled this if we're emitting broken functions
  if (false)
    LiftedModule->dump();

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

void mc2llvm::checkInstSupport(Instruction &i, const DataLayout &DL,
                               set<Type *> &typeSet) {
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
    auto *ty = op.get()->getType();
    addType(ty);
    if (auto *pty = dyn_cast<PointerType>(ty)) {
      if (pty->getAddressSpace() != 0) {
        *out << "\nERROR: address spaces other than 0 are unsupported\n\n";
        exit(-1);
      }
    }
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
  if (isa<InvokeInst>(&i)) {
    *out << "\nERROR: invoke instructions not supported\n\n";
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
    if (isa<InlineAsm>(cb->getCalledOperand()) && !supportsInlineAsm()) {
      *out << "\nERROR: inline assembly not supported\n\n";
      exit(-1);
    }
    // An operand bundle changes what a call does, and the lifter ignores
    // bundles, so a call carrying one cannot be verified -- kcfi, for
    // instance, has the backend emit a type check and a trap table that we
    // would otherwise choke on much later, while parsing the assembly.
    // Bundles on llvm.assume are the exception: they only carry facts about
    // values, and are already modeled.
    if (cb->hasOperandBundles() &&
        cb->getIntrinsicID() != Intrinsic::assume) {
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
        }
      } else {
        for (auto arg = callee->arg_begin(); arg != callee->arg_end(); ++arg) {

          // RISC-V passes vectors in RVV register groups, and its lifter's
          // doCall() asks the calling convention model whether it can
          // place each one. nobody models SVE
          if (ccTarget() == CCAssigner::Target::AArch64) {
            if (isa<ScalableVectorType>(arg->getType())) {
              *out << "\nERROR: calls that pass or return vectors are not "
                      "supported yet\n\n";
              exit(-1);
            }
            if (auto *vTy = dyn_cast<VectorType>(arg->getType()))
              checkVectorTy(vTy);
          }

          if (arg->hasByValAttr()) {
            *out << "\nERROR: we don't support the byval parameter attribute "
                    "yet\n\n";
            exit(-1);
          }
        }
      }

      auto name = (string)callee->getName();

      if (name != "llvm.fake.use" && callee->isVarArg()) {
        *out << "\nERROR: varargs not supported\n\n";
        exit(-1);
      }

      if (name.find("llvm.memcpy.element.unordered.atomic") != string::npos) {
        *out << "\nERROR: atomic instrinsics not supported\n\n";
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
        *out << "\nERROR: llvm.objc instrinsics not supported\n\n";
        exit(-1);
      }

      if (name.find("llvm.thread") != string::npos) {
        *out << "\nERROR: llvm.thread instrinsics not supported\n\n";
        exit(-1);
      }

      if ((name.find("llvm.experimental.gc") != string::npos) ||
          (name.find("llvm.experimental.stackmap") != string::npos)) {
        *out << "\nERROR: llvm GC instrinsics not supported\n\n";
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

void mc2llvm::checkVectorTy(VectorType *Ty) {
  auto *EltTy = Ty->getElementType();
  int Width = -1;
  if (auto *IntTy = dyn_cast<IntegerType>(EltTy)) {
    Width = IntTy->getBitWidth();
    if (Width != 8 && Width != 16 && Width != 32 && Width != 64)
      goto vec_error;
  } else if (EltTy->isFloatTy()) {
    Width = 32;
  } else if (EltTy->isDoubleTy()) {
    Width = 64;
  } else {
    *out << "\nERROR: Only vectors of integer, f32, f64, supported for now\n\n";
    exit(-1);
  }
  {
    auto Count = Ty->getElementCount().getFixedValue();
    auto VecSize = (Count * Width) / 8;
    if (VecSize != 8 && VecSize != 16)
      goto vec_error;
    return;
  }
vec_error:
  // FIXME -- this is an AAPCS64 rule that we currently apply to every
  // backend. it should move behind checkTypeSupport so each backend can
  // state its own vector ABI constraints
  *out << "\nERROR: Only short vectors 8 and 16 bytes long are supported, "
          "in parameters and return values; please see Section 5.4 of "
          "AAPCS64 for more details\n\n";
  exit(-1);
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
  CCAssigner CC(ccTarget(), srcFn->getParent()->getDataLayout(),
                srcFn->getReturnType());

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
    // a scalable vector's size is not a plain number, and RISC-V passes
    // fixed-length vectors in RVV register groups; either way, whether we
    // can pass it is entirely up to the calling convention model
    if (isa<ScalableVectorType>(ty) ||
        (ty->isVectorTy() && ccTarget() == CCAssigner::Target::RISCV64)) {
      auto loc = CC.assignArg(ty);
      if (!canPlace(loc)) {
        *out << "\nERROR: Unsupported function argument: a "
             << typeToString(ty) << " would be passed at " << toString(loc)
             << ", which we don't support yet\n\n";
        exit(-1);
      }
      continue;
    }

    auto &DL = srcFn->getParent()->getDataLayout();
    auto orig_width = DL.getTypeSizeInBits(ty);
    if (auto vTy = dyn_cast<VectorType>(ty)) {
      checkVectorTy(vTy);
      if (orig_width > 128) {
        *out << "\nERROR: Vector arguments >128 bits not supported\n\n";
        exit(-1);
      }
    }

    // an integer wider than one register travels in several, and we can
    // place it as long as every limb lands in a register
    auto loc = CC.assignArg(ty);
    if (!canPlace(loc)) {
      *out << "\nERROR: Unsupported function argument: a " << orig_width
           << "-bit value would be passed at " << toString(loc)
           << ", which we don't support yet\n\n";
      exit(-1);
    }
  }

  auto *retTy = srcFn->getReturnType();
  bool retViaCC = isa<ScalableVectorType>(retTy) ||
                  (retTy->isVectorTy() &&
                   ccTarget() == CCAssigner::Target::RISCV64);
  if (auto RT = dyn_cast<FixedVectorType>(retTy); RT && !retViaCC)
    checkVectorTy(RT);
  if (retViaCC && !canPlace(CC.retLoc())) {
    *out << "\nERROR: Unsupported Function Return: a "
         << typeToString(srcFn->getReturnType()) << " would be returned at "
         << toString(CC.retLoc()) << ", which we don't support yet\n\n";
    exit(-1);
  }

  if (srcFn->getReturnType()->isStructTy()) {
    *out << "\nERROR: we don't support structures in return values yet\n\n";
    exit(-1);
  }
  if (srcFn->getReturnType()->isArrayTy()) {
    *out << "\nERROR: we don't support arrays in return values yet\n\n";
    exit(-1);
  }
  set<Type *> typeSet;
  auto &DL = srcFn->getParent()->getDataLayout();
  unsigned llvmInstCount = 0;

  totalAllocas = 0;
  for (auto &bb : *srcFn) {
    for (auto &i : bb) {
      checkInstSupport(i, DL, typeSet);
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

  debug() << llvmInstCount << " LLVM instructions in source function\n";
}

void mc2llvm::nameGlobals(Module *M) {
  int num = 0;
  for (auto G = M->global_begin(); G != M->global_end(); ++G) {
    if (G->hasName())
      continue;
    G->setName("g" + std::to_string(num++));
  }
  num = 0;
  for (auto &F : *M) {
    if (F.hasName())
      continue;
    F.setName("f" + std::to_string(num++));
  }
}

/*
 * a function that have the sext or zext attribute on its return value
 * is awkward: this obligates the function to sign- or zero-extend the
 * return value. backends that don't check this explicitly make the
 * function return a wider type, which requires cloning the function.
 *
 * cloning a function is an awkward case and we'd like to thoroughly
 * test that sort of code, so we just unconditionally do that even
 * when we don't actually need to.
 */
Function *mc2llvm::adjustSrc(Function *srcFn) {
  auto *origRetTy = srcFn->getReturnType();

  if (!(origRetTy->isIntegerTy() || origRetTy->isVectorTy() ||
        origRetTy->isPointerTy() || origRetTy->isVoidTy() ||
        origRetTy->isFloatingPointTy())) {
    *out << "\nERROR: Unsupported Function Return Type: Only int, ptr, vec, "
            "float, and void supported for now\n\n";
    exit(-1);
  }

  auto &DL = srcFn->getParent()->getDataLayout();
  // a scalable return has no fixed width
  bool scalableRet = isa<ScalableVectorType>(origRetTy);
  origRetWidth = origRetTy->isVoidTy() || scalableRet
                     ? 0
                     : unsigned(DL.getTypeSizeInBits(origRetTy));

  if (scalableRet || (origRetTy->isVectorTy() &&
                      ccTarget() == CCAssigner::Target::RISCV64)) {
    // checkSupport() already asked the calling convention model
  } else if (origRetTy->isVectorTy()) {
    if (origRetWidth > 128) {
      *out << "\nERROR: Unsupported Function Return: vector > 128 bits\n\n";
      exit(-1);
    }
  } else {
    auto retLoc = CCAssigner(ccTarget(), DL, origRetTy).retLoc();
    if (!canPlace(retLoc)) {
      *out << "\nERROR: Unsupported Function Return: a " << origRetWidth
           << "-bit value would be returned at " << toString(retLoc)
           << ", which we don't support yet\n\n";
      exit(-1);
    }
  }

  // FIXME -- some of this is ARM-specific, we need a hook into
  // target-specific code here

  has_ret_attr = srcFn->hasRetAttribute(Attribute::SExt) ||
                 srcFn->hasRetAttribute(Attribute::ZExt);

  Type *actualRetTy = nullptr;
  if (needsReturnTypeWidening() && has_ret_attr && origRetWidth != 32 &&
      origRetWidth != 64) {
    auto *i32 = Type::getIntNTy(srcFn->getContext(), 32);
    auto *i64 = Type::getIntNTy(srcFn->getContext(), 64);

    // build this first to avoid iterator invalidation
    vector<ReturnInst *> RIs;
    for (auto &BB : *srcFn)
      for (auto &I : BB)
        if (auto *RI = dyn_cast<ReturnInst>(&I))
          RIs.push_back(RI);

    for (auto RI : RIs) {
      BasicBlock::iterator it{RI};
      auto retVal = RI->getReturnValue();
      auto Name = retVal->getName();
      if (origRetTy->isVectorTy()) {
        retVal = new BitCastInst(
            retVal, Type::getIntNTy(srcFn->getContext(), origRetWidth),
            Name + "_bitcast", it);
      }
      if (srcFn->hasRetAttribute(Attribute::ZExt)) {
        retVal = new ZExtInst(retVal, i64, Name + "_zext", it);
      } else {
        if (origRetWidth < 32) {
          auto sext = new SExtInst(retVal, i32, Name + "_sext", it);
          retVal = new ZExtInst(sext, i64, Name + "_zext", it);
        } else {
          retVal = new SExtInst(retVal, i64, Name + "_sext", it);
        }
      }
      ReturnInst::Create(srcFn->getContext(), retVal, it);
      RI->eraseFromParent();
    }
    actualRetTy = i64;
  } else {
    actualRetTy = origRetTy;
  }

  FunctionType *NFTy =
      FunctionType::get(actualRetTy, srcFn->getFunctionType()->params(), false);
  Function *NF =
      Function::Create(NFTy, srcFn->getLinkage(), srcFn->getAddressSpace(),
                       srcFn->getName(), srcFn->getParent());

  // TODO -- it's probably not ok to copy all flags this way, we need
  // to be picky and think hard about this
  NF->copyAttributesFrom(srcFn);

  NF->splice(NF->begin(), srcFn);
  NF->takeName(srcFn);
  srcFn->replaceAllUsesWith(NF);

  for (Function::arg_iterator I = srcFn->arg_begin(), E = srcFn->arg_end(),
                              I2 = NF->arg_begin();
       I != E; ++I, ++I2) {
    I->replaceAllUsesWith(&*I2);
  }

  srcFn->eraseFromParent();
  return NF;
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
      auto *value = SelectInst::Create(ci->getArgOperand(1), ci->getArgOperand(0),
                                      PoisonValue::get(ci->getType()), "",
                                      ci->getIterator());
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
   * returned by myalloc(), so it was free to mark calls as "tail"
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
    return; // myalloc was optimized out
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
      if (saved.empty())
        return nullopt;
      cur = saved.back();
      saved.pop_back();
      break;
    case Ev::Escape: {
      auto *p = (const uint8_t *)e.bytes.data();
      auto *end = p + e.bytes.size();
      if (p == end)
        return nullopt;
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
