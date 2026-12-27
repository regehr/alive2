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
class TargetMachine;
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
 * give every unnamed global variable and function a name. this must
 * happen before generateAsm(): otherwise llc's Mangler calls them
 * __unnamed_N, and the lifter can't find them by name
 */
void nameGlobals(llvm::Module *M);

/*
 * add debug into to an IR file that will help the lifter figure out
 * which LLVM instruction each asm instruction came from
 */
void addDebugInfo(llvm::Function *srcFn,
                  std::unordered_map<unsigned, llvm::Instruction *> &lineMap);

/*
 * lower LLVM IR to textual assembly with TM, as llc would. the module's
 * triple, data layout, and function attributes must already have been
 * resolved against the command line the way llc does it (see
 * backend-tv.cpp). if FrameSizes is given, it receives the stack frame
 * size in bytes, as computed by the code generator, of each function
 * whose frame size is a compile-time constant
 */
std::unique_ptr<llvm::MemoryBuffer>
generateAsm(llvm::Module &, llvm::TargetMachine &TM,
            std::map<std::string, uint64_t> *FrameSizes = nullptr);

/*
 * marks the placeholders that mc2llvm::createSharedInt() makes; the value
 * of the attribute is the key
 */
constexpr const char *sharedIntAttr = "backend-tv-shared-int";

/*
 * lift textual assembly to LLVM IR. TM should be the target machine
 * used to generate the assembly, and lineMap should
 * come from addDebugInfo(). it's fine to pass an empty
 * lineMap. return value is a source/target pair that is ready for an
 * Alive2 refinement check. the source function is returned because it
 * has been rewritten, for example to implement ABI checks. frameBytes is
 * the function's stack frame size from generateAsm(), if known; without
 * it the lifter works the size out from the CFA directives.
 * handwrittenAsm says that the assembly didn't come from generateAsm().
 */
std::pair<llvm::Function *, llvm::Function *>
liftFunc(llvm::Function *, std::unique_ptr<llvm::MemoryBuffer>,
         std::unordered_map<unsigned, llvm::Instruction *> &lineMap,
         std::string optimize_tgt, std::ostream *out, llvm::TargetMachine &TM,
         std::optional<uint64_t> frameBytes = std::nullopt,
         bool handwrittenAsm = false);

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
