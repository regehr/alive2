#include "backend_tv/lifter.h"

#include "llvm/CodeGen/MachineFrameInfo.h"
#include "llvm/CodeGen/MachineFunction.h"
#include "llvm/CodeGen/MachineFunctionPass.h"
#include "llvm/CodeGen/TargetPassConfig.h"
#include "llvm/CodeGen/TargetRegisterInfo.h"
#include "llvm/CodeGen/TargetSubtargetInfo.h"
#include "llvm/IR/DiagnosticHandler.h"
#include "llvm/IR/DiagnosticInfo.h"
#include "llvm/IR/DiagnosticPrinter.h"
#include "llvm/IR/LegacyPassManager.h"
#include "llvm/IR/Module.h"
#include "llvm/Pass.h"
#include "llvm/Support/MemoryBuffer.h"
#include "llvm/Target/RegisterTargetPassConfigCallback.h"
#include "llvm/Target/TargetMachine.h"
#include "llvm/Transforms/Utils/Cloning.h"

#include <cassert>
#include <iostream>
#include <memory>

using namespace std;
using namespace llvm;
using namespace lifter;

SmallString<1024> Asm;

namespace {
// codegen reports some problems, such as inline asm whose constraints it
// can't satisfy, as error diagnostics and then carries on, emitting
// assembly that doesn't implement the source. comparing against that would
// report a bogus mismatch, so an error from codegen is fatal
struct CodegenDiagnosticHandler : DiagnosticHandler {
  bool handleDiagnostics(const DiagnosticInfo &DI) override {
    if (DI.getSeverity() != DS_Error)
      return false; // let LLVM print warnings and remarks as usual
    string msg;
    raw_string_ostream os(msg);
    DiagnosticPrinterRawOStream DP(os);
    DI.print(DP);
    cerr << "\nERROR: code generation failed: " << msg << "\n\n";
    exit(-1);
  }
};
} // namespace

string lifter::effectiveCPU(const Function &F, const char *DefaultCPU) {
  if (F.hasFnAttribute("target-cpu"))
    return F.getFnAttribute("target-cpu").getValueAsString().str();
  return DefaultCPU;
}

string lifter::effectiveFeatures(const Function &F,
                                 const char *DefaultFeatures) {
  if (!F.hasFnAttribute("target-features"))
    return DefaultFeatures;
  string features =
      F.getFnAttribute("target-features").getValueAsString().str();
  if (DefaultFeatures[0] != '\0')
    features += string(",") + DefaultFeatures;
  return features;
}

void appendTargetFeatures(std::unique_ptr<llvm::Module> &MClone,
                          const char *DefaultFeatures) {
  for (llvm::Function &F : *MClone)
    if (F.hasFnAttribute("target-features"))
      F.addFnAttr("target-features", effectiveFeatures(F, DefaultFeatures));
}

namespace {

/*
 * runs right after prologue/epilogue insertion, once the frame layout is
 * final, and records how many bytes below its entry SP the function's
 * frame reaches. unlike the CFA directives, this doesn't depend on
 * whether the function has a frame pointer. leaves the result unset when
 * the size isn't a compile-time constant: variable-sized objects, or
 * scalable (SVE/RVV) stack objects, whose size depends on vscale
 */
struct RecordFrameSize : public MachineFunctionPass {
  static char ID;
  map<string, uint64_t> &Sizes;

  RecordFrameSize(map<string, uint64_t> &Sizes)
      : MachineFunctionPass(ID), Sizes(Sizes) {}

  StringRef getPassName() const override {
    return "backend-tv frame size recorder";
  }

  void getAnalysisUsage(AnalysisUsage &AU) const override {
    AU.setPreservesAll();
    MachineFunctionPass::getAnalysisUsage(AU);
  }

  bool runOnMachineFunction(MachineFunction &MF) override {
    auto &MFI = MF.getFrameInfo();
    if (MFI.hasVarSizedObjects())
      return false;
    for (int i = MFI.getObjectIndexBegin(); i != MFI.getObjectIndexEnd(); ++i)
      if (!MFI.isDeadObjectIndex(i) &&
          MFI.getStackID(i) != TargetStackID::Default)
        return false;
    // the stack size includes the callee-saved area and outgoing call
    // arguments. a realigned frame can additionally lose up to MaxAlign
    // bytes to padding when SP is rounded down
    uint64_t size = MFI.getStackSize();
    if (MF.getSubtarget().getRegisterInfo()->hasStackRealignment(MF))
      size += MFI.getMaxAlign().value();
    Sizes[MF.getName().str()] = size;
    return false;
  }
};

char RecordFrameSize::ID = 0;

} // namespace

unique_ptr<MemoryBuffer>
lifter::generateAsm(Module &M, const Target *Targ, Triple DefaultTT,
                    const char *DefaultCPU, const char *DefaultFeatures,
                    map<string, uint64_t> *FrameSizes) {
  assert(DefaultFeatures && "[generateAsm] DefaultFeatures must be set");
  TargetOptions Opt;
  // TargetOptions::FloatABIType is gone; the float ABI now comes from the
  // triple, and Triple::getDefaultFloatABI() is Hard for both aarch64-linux
  // and riscv64-linux, so this matches the previous behavior
  auto RM = optional<Reloc::Model>();
  unique_ptr<TargetMachine> TM(Targ->createTargetMachine(
      DefaultTT, DefaultCPU, DefaultFeatures, Opt, RM));

  // we should never allow machine outlining
  TM->setMachineOutliner(false);
  TM->setSupportsDefaultOutlining(false);

  Asm = "";
  raw_svector_ostream os(Asm);

  // the pass config callback is the only way to put a pass inside the
  // codegen pipeline; one appended to the pass manager after
  // addPassesToEmitFile() would run after FreeMachineFunctionPass. the
  // registration is global, so scope it to this call
  map<string, uint64_t> sizes;
  RegisterTargetPassConfigCallback recordFrameSize(
      [&sizes](TargetMachine &, PassManagerBase &, TargetPassConfig *PC) {
        PC->insertPass(&PrologEpilogCodeInserterID,
                       IdentifyingPassPtr(new RecordFrameSize(sizes)));
      });

  legacy::PassManager pass;
  if (TM->addPassesToEmitFile(pass, os, nullptr, CodeGenFileType::AssemblyFile,
                              false)) {
    cerr << "\nERROR: Failed to add pass to generate assembly\n\n";
    exit(-1);
  }
  /*
   * sigh... running these passes changes the module, and some of
   * these changes are non-trivial refinements
   */
  auto MClone = CloneModule(M);
  MClone->setDataLayout(TM->createDataLayout());

  if (DefaultFeatures[0] != '\0')
    appendTargetFeatures(MClone, DefaultFeatures);

  auto &Ctx = MClone->getContext();
  auto oldHandler = Ctx.getDiagnosticHandler();
  Ctx.setDiagnosticHandler(make_unique<CodegenDiagnosticHandler>());
  pass.run(*MClone.get());
  Ctx.setDiagnosticHandler(std::move(oldHandler));
  if (FrameSizes)
    *FrameSizes = std::move(sizes);
  return MemoryBuffer::getMemBuffer(Asm.c_str());
}
