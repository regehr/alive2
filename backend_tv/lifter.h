#pragma once

#include <map>
#include <optional>
#include <ostream>
#include <string>

#include "llvm/IR/Module.h"
#include "llvm/MC/TargetRegistry.h"

namespace llvm {
class Constant;
class Function;
class MCTargetOptions;
class VectorType;
namespace cl {
class LibraryOptionsContext;
}
} // namespace llvm

namespace lifter {

/*
 * the context that holds the values of LLVM's per-context library
 * options, such as the MC flags
 */
llvm::cl::LibraryOptionsContext &libraryOptions();

/*
 * the MC target options given on the command line
 */
llvm::MCTargetOptions getMCTargetOptions();

/*
 * debug() writes to debugOut unless --terse is set
 */
extern std::ostream *debugOut;
std::ostream &debug();

/*
 * add debug into to an IR file that will help the lifter figure out
 * which LLVM instruction each asm instruction came from
 */
void addDebugInfo(llvm::Function *srcFn,
                  std::unordered_map<unsigned, llvm::Instruction *> &lineMap);

/*
 * the CPU and subtarget features that llc compiles F for, given the
 * target-wide defaults. llc uses a function's "target-cpu" and
 * "target-features" attributes in place of the target machine's (see
 * AArch64TargetMachine::getSubtargetImpl), and generateAsm() appends the
 * default features to the function's own, so that the defaults are never
 * lost. the lifter has to parse the assembly with the same features, or it
 * rejects any instruction from an extension the defaults don't include
 */
std::string effectiveCPU(const llvm::Function &F, const char *DefaultCPU);
std::string effectiveFeatures(const llvm::Function &F,
                              const char *DefaultFeatures);

/*
 * lower LLVM IR to textual assembly. if FrameSizes is given, it receives
 * the stack frame size in bytes, as computed by the code generator, of
 * each function whose frame size is a compile-time constant
 */
std::unique_ptr<llvm::MemoryBuffer>
generateAsm(llvm::Module &, const llvm::Target *Targ, llvm::Triple DefaultTT,
            const char *DefaultCPU, const char *DefaultFeatures,
            std::map<std::string, uint64_t> *FrameSizes = nullptr);

/*
 * lift textual assembly to LLVM IR. the target arguments should be
 * the same as those used to generate assembly, and lineMap should
 * come from addDebugInfo(). it's fine to pass an empty
 * lineMap. return value is a source/target pair that is ready for an
 * Alive2 refinement check. the source function is returned because it
 * has been rewritten, for example to implement ABI checks. frameBytes is
 * the function's stack frame size from generateAsm(), if known; without
 * it the lifter works the size out from the CFA directives.
 */
std::pair<llvm::Function *, llvm::Function *>
liftFunc(llvm::Function *, std::unique_ptr<llvm::MemoryBuffer>,
         std::unordered_map<unsigned, llvm::Instruction *> &lineMap,
         std::string optimize_tgt, std::ostream *out, const llvm::Target *Targ,
         llvm::Triple DefaultTT, const char *DefaultCPU,
         const char *DefaultFeatures,
         std::optional<uint64_t> frameBytes = std::nullopt);

/*
 * random utility function
 */
inline std::string moduleToString(llvm::Module *M) {
  std::string sss;
  llvm::raw_string_ostream ss(sss);
  M->print(ss, nullptr);
  return sss;
}

} // namespace lifter
