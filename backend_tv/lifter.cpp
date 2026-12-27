#include "llvm/IR/DIBuilder.h"
#include "llvm/IR/DebugInfo.h"
#include "llvm/IR/InstIterator.h"
#include "llvm/IR/Verifier.h"
#include "llvm/MC/MCTargetOptionsCommandFlags.h"
#include "llvm/Support/ErrorHandling.h"
#include "llvm/Support/LibraryOptionsContext.h"

#include "backend_tv/arm2llvm.h"
#include "backend_tv/lifter.h"
#include "backend_tv/mc2llvm.h"
#include "backend_tv/riscv2llvm.h"
#include "llvm_util/llvm_optimizer.h"

using namespace std;
using namespace llvm;
using namespace lifter;

namespace lifter {

std::ostream *debugOut = nullptr;

std::ostream &debug() {
  static std::ostream discard(nullptr);
  return debugOut ? *debugOut : discard;
}

cl::LibraryOptionsContext &libraryOptions() {
  static cl::LibraryOptionsContext Ctx;
  return Ctx;
}

MCTargetOptions getMCTargetOptions() {
  auto Options = mc::getMCTargetOptions(libraryOptions());
  Options.LibraryOptions = &libraryOptions();
  return Options;
}

void nameGlobals(Module *M) {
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

void addDebugInfo(Function *srcFn,
                  unordered_map<unsigned, Instruction *> &lineMap) {
  auto &M = *srcFn->getParent();

  // start with a clean slate
  StripDebugInfo(M);

  M.setModuleFlag(Module::Warning, "Dwarf Version", dwarf::DWARF_VERSION);
  M.setModuleFlag(Module::Warning, "Debug Info Version",
                  DEBUG_METADATA_VERSION);

  auto &Ctx = srcFn->getContext();

  DIBuilder DBuilder(M);
  auto DIF = DBuilder.createFile("foo.ll", ".");
  auto CU = DBuilder.createCompileUnit(dwarf::DW_LANG_C, DIF, "backend-tv",
                                       false, "", 0);
  auto Ty = DBuilder.createSubroutineType(DBuilder.getOrCreateTypeArray({}));
  auto SP = DBuilder.createFunction(CU, srcFn->getName(), StringRef(), DIF, 0,
                                    Ty, 0, DINode::FlagPrototyped,
                                    DISubprogram::SPFlagDefinition);
  srcFn->setSubprogram(SP);
  // line 0 means "no source location": the backend gives it to an
  // instruction it made by merging others from different lines, so no
  // instruction may be numbered 0
  unsigned line = 1;
  for (auto &bb : *srcFn) {
    for (auto &i : bb) {
      lineMap[line] = &i;
      i.setDebugLoc(DILocation::get(Ctx, line, 0, SP));
      ++line;
    }
  }

#if 0
    M.dump();
    *out << "\n\n\n";
#endif

  DBuilder.finalize();
  verifyModule(M);
}

// the calls in fn to the placeholders made by mc2llvm::createSharedInt()
static vector<pair<string, CallInst *>> sharedIntCalls(Function &fn) {
  vector<pair<string, CallInst *>> calls;
  for (auto &i : instructions(fn))
    if (auto *ci = dyn_cast<CallInst>(&i))
      if (auto *callee = ci->getCalledFunction();
          callee && callee->hasFnAttribute(sharedIntAttr))
        calls.emplace_back(
            callee->getFnAttribute(sharedIntAttr).getValueAsString().str(), ci);
  return calls;
}

// replace fn with a function that has an extra noundef argument for each
// shared integer, and that uses it in place of the calls to the placeholder
static Function *addSharedIntArgs(Function *fn,
                                  const map<string, Type *> &shared) {
  auto calls = sharedIntCalls(*fn);

  auto *oldTy = fn->getFunctionType();
  SmallVector<Type *, 8> params(oldTy->params());
  for (auto &[key, ty] : shared)
    params.push_back(ty);
  auto *newFn = Function::Create(
      FunctionType::get(oldTy->getReturnType(), params, oldTy->isVarArg()),
      fn->getLinkage(), fn->getAddressSpace(), "", fn->getParent());
  newFn->copyAttributesFrom(fn);
  newFn->copyMetadata(fn, 0);
  newFn->splice(newFn->begin(), fn);

  auto *newArg = newFn->arg_begin();
  for (auto &arg : fn->args()) {
    arg.replaceAllUsesWith(newArg);
    newArg->takeName(&arg);
    ++newArg;
  }
  map<string, Argument *> argFor;
  for (auto &[key, ty] : shared) {
    newArg->setName("shared_" + key);
    newArg->addAttr(Attribute::NoUndef);
    argFor[key] = newArg++;
  }
  for (auto &[key, ci] : calls) {
    ci->replaceAllUsesWith(argFor.at(key));
    ci->eraseFromParent();
  }

  // a function that calls itself, or takes its own address, still refers to
  // the original, which Alive2 treats as an unknown function either way
  if (fn->use_empty()) {
    newFn->takeName(fn);
    fn->eraseFromParent();
  } else {
    newFn->setName(fn->getName() + ".shared");
    fn->deleteBody();
    fn->setComdat(nullptr);
    fn->clearMetadata();
  }
  return newFn;
}

// turn the integers that src and tgt share into arguments. this comes last,
// so that neither code generation nor lifting sees the extra arguments
static pair<Function *, Function *> shareInts(Function *src, Function *tgt) {
  map<string, Type *> shared;
  for (auto *fn : {src, tgt})
    for (auto &[key, ci] : sharedIntCalls(*fn))
      shared[key] = ci->getType();
  if (shared.empty())
    return {src, tgt};
  return {addSharedIntArgs(src, shared), addSharedIntArgs(tgt, shared)};
}

pair<Function *, Function *>
liftFunc(Function *srcFn, unique_ptr<MemoryBuffer> MB,
         std::unordered_map<unsigned, llvm::Instruction *> &lineMap,
         std::string optimize_tgt, std::ostream *out, TargetMachine &TM,
         optional<uint64_t> frameBytes, bool handwrittenAsm) {
  auto arch = TM.getTargetTriple().getArch();
  unique_ptr<mc2llvm> lifter;
  if (arch == Triple::aarch64) {
    lifter = make_unique<arm2llvm>(srcFn, std::move(MB), lineMap, out, TM);
  } else if (arch == Triple::riscv64) {
    lifter = make_unique<riscv2llvm>(srcFn, std::move(MB), lineMap, out, TM);
  } else {
    // backend-tv rejects any other backend before we get here
    llvm_unreachable("nonexistent backend");
  }

  lifter->optimizeTgt = optimize_tgt;
  lifter->codegenFrameBytes = frameBytes;
  lifter->handwrittenAsm = handwrittenAsm;
  auto [adjustedSrc, tgtFn] = lifter->run();

  lifter->clobberStackAtCalls();
  lifter->protectMemoryAccesses();

  auto tgtModule = tgtFn->getParent();

  debug() << "\n\nabout to optimize lifted code:\n\n";
  debug() << moduleToString(tgtModule) << std::endl;

  auto err = llvm_util::optimize_module(*tgtModule, optimize_tgt);
  if (!err.empty()) {
    *out << "\n\nERROR running LLVM optimizations:\n";
    *out << err << "\n";
    exit(-1);
  }

  // Keep general LLVM optimization before this fixup: it restores unknown
  // machine values as freeze poison, which LLVM could otherwise refine to zero.
  lifter->fixupOptimizedTgt(tgtFn);
  tie(adjustedSrc, tgtFn) = shareInts(adjustedSrc, tgtFn);

  debug() << "\n\noptimized lifted code:\n\n";
  debug() << moduleToString(tgtModule) << std::endl;

  return make_pair(adjustedSrc, tgtFn);
}

} // namespace lifter
