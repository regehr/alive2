// Copyright (c) 2018-present The Alive2 Authors.
// Distributed under the MIT license that can be found in the LICENSE file.

#include "backend_tv/lifter.h"
#include "cache/cache.h"
#include "llvm_util/compare.h"
#include "llvm_util/llvm2alive.h"
#include "llvm_util/utils.h"
#include "tools/transform.h"
#include "util/version.h"

#include "Target/RISCV/RISCVSubtarget.h"
#include "llvm/ADT/SetVector.h"
#include "llvm/CodeGen/CommandFlags.h"
#include "llvm/IR/IRBuilder.h"
#include "llvm/IR/InstIterator.h"
#include "llvm/IR/IntrinsicInst.h"
#include "llvm/IR/PatternMatch.h"
#include "llvm/IR/Verifier.h"
#include "llvm/IRReader/IRReader.h"
#include "llvm/MC/MCSubtargetInfo.h"
#include "llvm/MC/TargetRegistry.h"
#include "llvm/Support/CodeGen.h"
#include "llvm/Support/InitLLVM.h"
#include "llvm/Support/SourceMgr.h"
#include "llvm/Support/TargetSelect.h"
#include "llvm/Support/raw_os_ostream.h"
#include "llvm/TargetParser/Host.h"
#include "llvm/Transforms/Utils/Cloning.h"
#include "llvm/Transforms/Utils/Local.h"

#include <bit>
#include <fstream>
#include <iostream>
#include <sstream>

using namespace tools;
using namespace util;
using namespace std;
using namespace llvm_util;

#define LLVM_ARGS_PREFIX ""
#define ARGS_SRC_TGT
#define ARGS_REFINEMENT
#include "llvm_util/cmd_args_list.h"

namespace {

// like llc, read stdin by default
llvm::cl::opt<string> opt_file(llvm::cl::Positional,
                               llvm::cl::desc("bitcode_file"),
                               llvm::cl::init("-"),
                               llvm::cl::value_desc("filename"),
                               llvm::cl::cat(alive_cmdargs));

llvm::cl::opt<std::string>
    opt_fn(LLVM_ARGS_PREFIX "fn",
           llvm::cl::desc("Name of function to verify, without @ (default "
                          "= first function in the module)"),
           llvm::cl::cat(alive_cmdargs));

// the same as llc's -mtriple. the target is chosen exactly as llc chooses
// it, and the rest of llc's target flags (-march, -mcpu, -mattr, -mtune,
// and so on) are LLVM's own; see main()
llvm::cl::opt<string>
    opt_mtriple("mtriple", llvm::cl::desc("Override target triple for module"),
                llvm::cl::cat(alive_cmdargs));

// the same as llc's -O: the code generator's optimization level. like
// llc's, it is a prefix option taking one character, defaults to 2, and
// is passed to the TargetMachine; see compileModule() in
// llvm/tools/llc/llc.cpp
llvm::cl::opt<char>
    opt_O("O",
          llvm::cl::desc("Optimization level. [-O0, -O1, -O2, or -O3] "
                         "(default = '-O2')"),
          llvm::cl::Prefix, llvm::cl::init('2'), llvm::cl::cat(alive_cmdargs));

// TEMPORARY, TO BE REMOVED: -backend=aarch64|riscv64 is kept only for
// compatibility with scripts and habits from before backend-tv chose its
// target the way llc does. it is shorthand for the llc flags giving the
// target that backend-tv used to hard-code, and it is expanded into them
// before the command line is parsed, so it behaves exactly as if they
// had been given; in particular, if -mtriple is given too, whichever comes
// later on the command line wins. to remove it, delete this function and
// its use in main()
vector<string> expandTemporaryBackendOption(int argc, char **argv) {
  vector<string> args;
  for (int i = 0; i < argc; ++i) {
    string_view arg = argv[i];
    optional<string> value;
    for (string_view name : {"-backend", "--backend"}) {
      if (arg == name && i + 1 < argc)
        value = argv[++i];
      else if (arg.size() > name.size() && arg.starts_with(name) &&
               arg[name.size()] == '=')
        value = string(arg.substr(name.size() + 1));
      if (value)
        break;
    }
    if (!value) {
      args.emplace_back(arg);
    } else if (*value == "aarch64") {
      args.emplace_back("-mtriple=aarch64-unknown-linux-gnu");
    } else if (*value == "riscv64") {
      args.emplace_back("-mtriple=riscv64-unknown-linux-gnu");
      args.emplace_back("-mattr=+rva23u64");
    } else {
      cerr << "ERROR: -backend must be aarch64 or riscv64, not '" << *value
           << "'\n";
      exit(-1);
    }
  }
  return args;
}

llvm::cl::opt<string> opt_optimize_tgt(
    LLVM_ARGS_PREFIX "optimize-tgt",
    llvm::cl::desc("Optimize lifted code before performing translation "
                   "validation (default=O3)"),
    llvm::cl::cat(alive_cmdargs), llvm::cl::init("O3"));

llvm::cl::opt<bool> opt_skip_verification(
    LLVM_ARGS_PREFIX "skip-verification",
    llvm::cl::desc(
        "Perform lifting but skip the refinement check (default=false)"),
    llvm::cl::cat(alive_cmdargs), llvm::cl::init(false));

llvm::cl::opt<bool> opt_terse(
    LLVM_ARGS_PREFIX "terse",
    llvm::cl::desc("Report only the assembly, the refinement check and any "
                   "errors, without the lifter's progress trace; use "
                   "--terse=false for the full output (default=true)"),
    llvm::cl::cat(alive_cmdargs), llvm::cl::init(true));

llvm::cl::opt<string> opt_asm_output("asm-output",
                                     llvm::cl::desc("Save assembly to file "
                                                    "(default=no asm output)"),
                                     llvm::cl::cat(alive_cmdargs));

llvm::cl::opt<bool> save_lifted_ir(
    "save-lifted-ir",
    llvm::cl::desc("Save lifted LLVM IR to file (default=false)"),
    llvm::cl::init(false), llvm::cl::cat(alive_cmdargs));

llvm::cl::opt<bool> test_replace_ptrtoint(
    "test-replace-ptrtoint",
    llvm::cl::desc("Test the rewrite of ptr-int round trips into pointer "
                   "arithmetic, which is always applied to the lifted "
                   "code, by running it on the source (default=false)"),
    llvm::cl::init(false), llvm::cl::cat(alive_cmdargs));

llvm::cl::opt<string> opt_asm_input(
    "asm-input",
    llvm::cl::desc(
        "Use the provided file as lifted assembly, instead of "
        "lifting the LLVM IR; - means stdin. This is only for testing. "
        "(default=no asm input)"),
    llvm::cl::cat(alive_cmdargs));

// prints the assembly code. backend-tv emits debug info which we don't print
// when --terse is set.
void printAsm(llvm::StringRef Asm) {
  // whether the current section, and the one .previous returns to, is a
  // debug section. as in MCStreamer, every section change makes the old
  // current section the previous one, .pushsection saves both, and
  // .popsection restores both
  bool inDebugSection = false, prevDebugSection = false;
  llvm::SmallVector<std::pair<bool, bool>, 4> pushed;
  while (!Asm.empty()) {
    auto eol = Asm.find('\n');
    auto line = eol == llvm::StringRef::npos ? Asm : Asm.take_front(eol + 1);
    Asm = Asm.drop_front(line.size());
    if (opt_terse) {
      auto directive = line.trim();
      auto name = directive.take_until(llvm::isSpace);
      bool isDebug =
          directive.drop_front(name.size()).ltrim().starts_with(".debug_");
      if (name == ".section") {
        prevDebugSection = inDebugSection;
        inDebugSection = isDebug;
      } else if (name == ".pushsection") {
        pushed.push_back({inDebugSection, prevDebugSection});
        prevDebugSection = inDebugSection;
        inDebugSection = isDebug;
      } else if (name == ".popsection") {
        if (!pushed.empty())
          std::tie(inDebugSection, prevDebugSection) = pushed.pop_back_val();
      } else if (name == ".previous") {
        std::swap(inDebugSection, prevDebugSection);
      } else if (name == ".text" || name == ".data" || name == ".bss") {
        prevDebugSection = inDebugSection;
        inDebugSection = false;
      }
      if (inDebugSection || name == ".loc" || name == ".file")
        continue;
    }
    out->write(line.data(), line.size());
  }
}

llvm::ExitOnError ExitOnErr;
// the target machine that the source is compiled with, and the lifter
// models; set up in main()
unique_ptr<llvm::TargetMachine> TM;

// Alive2 is much slower when a function contains ptrtoint and inttoptr, and
// lifted code is full of address arithmetic that goes through integers. This
// class rewrites an inttoptr whose operand is computed from a ptrtoint, using
// only operations that have a pointer equivalent, to compute the pointer
// directly:
//
//   ptrtoint p              ->  p
//   add x, y                ->  gep i8, x', y
//   or disjoint x, y        ->  gep i8, x', y
//   sub x, y                ->  gep i8, x', (0 - y)
//   and x, -(2^k)           ->  ptrmask x', -(2^k)
//   select c, x, y          ->  select c, x', y'
//   phi x, y, ...           ->  phi x', y', ...
//
// where x' is the pointer equivalent of x.
//
// This is NOT sound for LLVM IR in general: the inttoptr may be based on any
// exposed pointer, but the new pointer is only based on p. It is for lifted
// code, where:
//
// - The target is checked in asm mode, in which an out-of-bounds pointer
//   accesses whatever block is at its address, as a physical one does.
//
// - Parameters aren't captures(none), which makes ptrtoint UB in Alive2;
//   mc2llvm::fixupOptimizedTgt() removes it.
//
// - Any nuw, nsw, or disjoint is right. We drop them, and so would hide the
//   poison from a wrong one. The lifter doesn't create these, LLVM's
//   optimizer adds them where it can prove them.
//
// An integer load feeding an inttoptr must not be turned into a pointer load,
// even in asm mode: the loaded bytes may come from more than one pointer, and
// Alive2's pointer load then returns the wrong address.
class RoundTripRewriter {
  using Value = llvm::Value;
  using Instruction = llvm::Instruction;

  llvm::Function &fn;
  const llvm::DataLayout &DL;
  // integers that might have a pointer equivalent; once solve() is done, the
  // ones that do
  llvm::SmallSetVector<Value *, 16> candidates;
  // a pointer may itself come from an inttoptr that we replace later on
  llvm::DenseMap<std::pair<Value *, llvm::Type *>, llvm::WeakTrackingVH>
      pointers;

  // the pointer that v is the full address of, if it's a ptrtoint
  Value *getBase(Value *v, llvm::Type *ptrTy) {
    // a narrower ptrtoint truncates the pointer, which its pointer equivalent
    // would not. these may be vectors, so compare element widths
    auto *cast = dyn_cast<llvm::PtrToIntOperator>(v);
    if (!cast || cast->getPointerOperand()->getType() != ptrTy ||
        cast->getType()->getScalarSizeInBits() !=
            DL.getPointerTypeSizeInBits(ptrTy))
      return nullptr;
    return cast->getPointerOperand();
  }

  static bool isAdd(Instruction *i) {
    if (auto *orInst = dyn_cast<llvm::PossiblyDisjointInst>(i))
      return orInst->isDisjoint();
    return i->getOpcode() == Instruction::Add;
  }

  static bool isAlignDown(Instruction *i) {
    const llvm::APInt *mask;
    return i->getOpcode() == Instruction::And &&
           llvm::PatternMatch::match(i->getOperand(1),
                                     llvm::PatternMatch::m_APInt(mask)) &&
           mask->isNegatedPowerOf2();
  }

  // the operands that could supply the pointer
  static llvm::SmallVector<Value *, 4> pointerOperands(Instruction *i) {
    if (isAdd(i))
      return {i->getOperand(0), i->getOperand(1)};
    if (i->getOpcode() == Instruction::Sub || isAlignDown(i))
      return {i->getOperand(0)};
    if (auto *sel = dyn_cast<llvm::SelectInst>(i))
      return {sel->getTrueValue(), sel->getFalseValue()};
    if (auto *phi = dyn_cast<llvm::PHINode>(i))
      return llvm::SmallVector<Value *, 4>(phi->incoming_values());
    return {};
  }

  // which operand of an add is the pointer? either works, since in asm mode
  // only the address matters, but Alive2 is faster if we guess right, and an
  // operand that's directly a ptrtoint is the better guess
  Value *addBase(Instruction *i, llvm::Type *ptrTy) {
    auto *x = i->getOperand(0), *y = i->getOperand(1);
    if (!candidates.contains(x) ||
        (candidates.contains(y) && !getBase(x, ptrTy) && getBase(y, ptrTy)))
      return y;
    return x;
  }

  // finds the integers that v is computed from that have a pointer equivalent
  void solve(Value *root, llvm::Type *ptrTy) {
    candidates.clear();
    candidates.insert(root);
    for (unsigned n = 0; n < candidates.size(); ++n)
      if (auto *i = dyn_cast<Instruction>(candidates[n]);
          i && !getBase(i, ptrTy))
        for (auto *op : pointerOperands(i))
          candidates.insert(op);

    // start by assuming that they all do, since phis can be cyclic, and
    // remove the ones that don't until nothing changes
    auto isBad = [&](Value *v) {
      if (getBase(v, ptrTy))
        return false;
      auto *i = dyn_cast<Instruction>(v);
      if (!i)
        return true;
      auto ops = pointerOperands(i);
      auto good = [&](Value *op) { return candidates.contains(op); };
      return ops.empty() ||
             !(isAdd(i) ? llvm::any_of(ops, good) : llvm::all_of(ops, good));
    };
    while (candidates.remove_if(isBad))
      ;
  }

  // the pointer equivalent of v, which goes next to v, so that it's available
  // wherever v is
  Value *getPointer(Value *v, llvm::Type *ptrTy) {
    if (auto it = pointers.find({v, ptrTy}); it != pointers.end())
      return it->second;
    if (auto *base = getBase(v, ptrTy))
      return base;

    auto *i = cast<Instruction>(v);
    if (auto *phi = dyn_cast<llvm::PHINode>(i)) {
      auto *newPhi = llvm::PHINode::Create(ptrTy, phi->getNumIncomingValues(),
                                           "", phi->getIterator());
      // before visiting the operands, which can depend on this phi
      pointers[{v, ptrTy}] = newPhi;
      for (unsigned n = 0; n < phi->getNumIncomingValues(); ++n)
        newPhi->addIncoming(getPointer(phi->getIncomingValue(n), ptrTy),
                            phi->getIncomingBlock(n));
      return newPhi;
    }

    llvm::IRBuilder<> B(i);
    Value *result;
    if (isAdd(i)) {
      auto *base = addBase(i, ptrTy);
      auto *offset = i->getOperand(base == i->getOperand(0) ? 1 : 0);
      result = B.CreateGEP(B.getInt8Ty(), getPointer(base, ptrTy), offset);
    } else if (i->getOpcode() == Instruction::Sub) {
      auto *base = getPointer(i->getOperand(0), ptrTy);
      result = B.CreateGEP(B.getInt8Ty(), base, B.CreateNeg(i->getOperand(1)));
    } else if (auto *sel = dyn_cast<llvm::SelectInst>(i)) {
      auto *x = getPointer(sel->getTrueValue(), ptrTy);
      auto *y = getPointer(sel->getFalseValue(), ptrTy);
      result = B.CreateSelect(sel->getCondition(), x, y);
    } else {
      assert(isAlignDown(i));
      auto *base = getPointer(i->getOperand(0), ptrTy);
      result =
          B.CreateIntrinsic(llvm::Intrinsic::ptrmask, {ptrTy, i->getType()},
                            {base, i->getOperand(1)});
    }
    pointers[{v, ptrTy}] = result;
    return result;
  }

public:
  RoundTripRewriter(llvm::Function &fn)
      : fn(fn), DL(fn.getParent()->getDataLayout()) {}

  void run() {
    // collect these first, since the rewrite adds and removes instructions
    llvm::SmallVector<llvm::IntToPtrInst *> casts;
    for (auto &i : instructions(fn))
      if (auto *cast = dyn_cast<llvm::IntToPtrInst>(&i))
        casts.push_back(cast);

    // integers that may be dead when we're done. they can have other users;
    // in lifted code, a single ptrtoint of the stack pointer typically feeds
    // every SP-relative address
    llvm::SmallVector<llvm::WeakTrackingVH> maybeDead;
    for (auto *cast : casts) {
      auto *addr = cast->getOperand(0);
      auto *ptrTy = cast->getType();
      solve(addr, ptrTy);
      if (!candidates.contains(addr))
        continue;
      cast->replaceAllUsesWith(getPointer(addr, ptrTy));
      cast->eraseFromParent();
      maybeDead.push_back(addr);
      for (auto *v : candidates)
        if (isa<llvm::PHINode>(v))
          maybeDead.push_back(v);
    }

    // the phis first: one in a loop keeps itself alive
    for (auto &v : maybeDead)
      if (auto *phi = dyn_cast_or_null<llvm::PHINode>(v))
        llvm::RecursivelyDeleteDeadPHINode(phi);
    llvm::RecursivelyDeleteTriviallyDeadInstructionsPermissive(maybeDead);
  }
};

// whether I involves a scalable type or llvm.vscale
bool usesVScale(const llvm::Instruction &I) {
  if (I.getType()->isScalableTy())
    return true;
  for (auto &Op : I.operands())
    if (Op->getType()->isScalableTy())
      return true;
  if (auto *AI = llvm::dyn_cast<llvm::AllocaInst>(&I))
    return AI->getAllocatedType()->isScalableTy();
  if (auto *GEP = llvm::dyn_cast<llvm::GetElementPtrInst>(&I))
    return GEP->getSourceElementType()->isScalableTy();
  if (auto *II = llvm::dyn_cast<llvm::IntrinsicInst>(&I))
    return II->getIntrinsicID() == llvm::Intrinsic::vscale;
  return false;
}

bool usesVScale(const llvm::Function &F) {
  return F.getReturnType()->isScalableTy() ||
         llvm::any_of(F.args(),
                      [](auto &A) { return A.getType()->isScalableTy(); }) ||
         llvm::any_of(llvm::instructions(F),
                      [](auto &I) { return usesVScale(I); });
}

void setVScale(unsigned vscale) {
  config::min_vscale = config::max_vscale = vscale;
}

// the vscales to check, in increasing order. this follows alive-tv: the 3
// smallest powers of two that the source supports, or all of them up to
// -max-vscale, or just the one given by -single-vscale. the difference is
// that VLEN = 64 * vscale must also be one that the target supports
vector<unsigned> getVScales(const llvm::Function &srcFn) {
  if (opt_single_vscale.getNumOccurrences())
    return {opt_single_vscale};

  // SVE isn't modeled, so nothing depends on vscale
  if (TM->getTargetTriple().getArch() != llvm::Triple::riscv64)
    return {2};

  // RVA23U64 needs VLEN >= 128, and the ISA needs VLEN <= 65536
  uint64_t Min = 2, Max = 1024;
  auto attr = srcFn.getFnAttribute(llvm::Attribute::VScaleRange);
  if (attr.isValid()) {
    Min = max<uint64_t>(Min, attr.getVScaleRangeMin());
    if (auto M = attr.getVScaleRangeMax())
      Max = min<uint64_t>(Max, *M);
  }
  // the code generator may assume any VLEN in this range, which comes from
  // Zvl*b, vscale_range, and -riscv-v-vector-bits-min/max. with -asm-input,
  // there is no code generator
  if (opt_asm_input == "") {
    auto &STI = *static_cast<const llvm::RISCVSubtarget *>(
        TM->getSubtargetImpl(srcFn));
    if (STI.hasVInstructions()) {
      Min = max<uint64_t>(Min, llvm::divideCeil(STI.getRealMinVLen(), 64));
      Max = min<uint64_t>(Max, STI.getRealMaxVLen() / 64);
    }
  }

  Min = std::bit_ceil(Min);
  Max = min<uint64_t>(Max, opt_max_vscale.getNumOccurrences() ? opt_max_vscale : 4 * Min);
  vector<unsigned> vscales;
  for (auto v = Min; v <= Max; v *= 2)
    vscales.push_back(v);
  if (vscales.empty()) {
    *out << "\nERROR: no vscale to check: the smallest one that the lifter, "
            "the source function, and the subtarget support is "
         << Min << ", but the largest is " << Max << "\n\n";
    exit(-1);
  }
  return vscales;
}

// checks refinement at one vscale after another, and reports a single
// verdict for all of them. this is the equivalent of
// Verifier::compareFunctions() for the case where each vscale has its own
// lifted code, and so its own pair of functions
class MultiVScaleVerifier {
  Verifier &verifier;
  Errors errs, reverseErrs;
  bool syntacticEq = true;

  // F2 refines F1? returns nullopt if Alive2 can't process the functions
  optional<Errors> check(llvm::Function &F1, llvm::Function &F2,
                         unsigned vscale, bool reverse) {
    auto &TLI = verifier.TLI;
    auto fn1 = llvm2alive(F1, TLI.getTLI(F1), true);
    auto fn2 = fn1 ? llvm2alive(F2, TLI.getTLI(F2), false, fn1->getGlobalVars())
                   : nullopt;
    if (!fn2) {
      *out << "ERROR: Could not translate '" << (fn1 ? F2 : F1).getName().str()
           << "' to Alive IR\n";
      return {};
    }

    Transform t;
    t.src = std::move(*fn1);
    t.tgt = std::move(*fn2);
    bool print = !config::quiet && !reverse;

    if (!verifier.always_verify) {
      stringstream ss1, ss2;
      t.src.print(ss1);
      t.tgt.print(ss2);
      if (std::move(ss1).str() == std::move(ss2).str()) {
        if (print)
          t.print(*out, {});
        return Errors();
      }
    }
    syntacticEq = false;

    verifier.smt_init.reset();
    t.preprocess();
    TransformVerify tv(t, false);
    if (print)
      t.print(*out, {});

    auto types = tv.getTypings();
    if (!types) {
      *out << "Transformation doesn't verify!\n"
              "ERROR: program doesn't type check!\n\n";
      return {};
    }
    // vscale is pinned, and everything else in LLVM IR has a concrete type,
    // so there is only one typing
    tv.fixupTypes(types);
    auto res = tv.verify();

    if (verifier.print_dot && !reverse) {
      auto suffix = ".vscale" + to_string(vscale);
      t.src.writeDot(("src" + suffix).c_str());
      t.tgt.writeDot(("tgt" + suffix).c_str());
    }
    return res;
  }

  static void printResult(const Errors &res, unsigned vscale, bool reverse) {
    // -quiet still shows which vscale is to blame for a failure
    if (config::quiet && !res)
      return;
    *out << "vscale = " << vscale << (reverse ? " (reverse)" : "")
         << (res.isUnsound()   ? ": incorrect"
             : res.isTimeout() ? ": timeout"
             : res             ? ": failed to prove"
                               : ": correct")
         << endl;
  }

public:
  MultiVScaleVerifier(Verifier &verifier) : verifier(verifier) {}

  // returns false if there's no point in checking further vscales. in that
  // case, or after the last one, call finish(), unless hadError() is set
  bool add(llvm::Function &F1, llvm::Function &F2, unsigned vscale) {
    auto res = check(F1, F2, vscale, false);
    if (!res) {
      ++verifier.num_errors;
      error = true;
      return false;
    }
    printResult(*res, vscale, false);
    errs.add(std::move(*res));
    if (errs.isUnsound())
      return false;

    // like alive-tv, only try the reverse direction if this one holds
    if (verifier.bidirectional && !errs && !reverseErrs.isUnsound()) {
      auto rev = check(F2, F1, vscale, true);
      if (!rev) {
        ++verifier.num_errors;
        error = true;
        return false;
      }
      printResult(*rev, vscale, true);
      reverseErrs.add(std::move(*rev));
    }
    return true;
  }

  bool hadError() const { return error; }

  void finish() {
    if (errs.hasWarnings())
      errs.printWarnings(*out);

    if (errs.isUnsound()) {
      *out << "Transformation doesn't verify!\n\n";
      if (!config::quiet)
        *out << errs << endl;
      ++verifier.num_unsound;
      return;
    }
    if (errs) {
      *out << errs << endl;
      ++verifier.num_failed;
      return;
    }
    *out << "Transformation seems to be correct!"
         << (syntacticEq ? " (syntactically equal)" : "") << "\n\n";
    ++verifier.num_correct;

    if (!verifier.bidirectional)
      return;
    if (!reverseErrs) {
      *out << "These functions seem to be equivalent!\n\n";
      return;
    }
    *out << (reverseErrs.isUnsound()
                 ? "Reverse transformation doesn't verify!\n\n"
                 : "Failed to verify the reverse transformation\n\n");
    if (!config::quiet)
      *out << reverseErrs << endl;
  }

private:
  bool error = false;
};

void doit(llvm::Module *srcModule, llvm::Function *srcFn, Verifier &verifier,
          llvm::TargetLibraryInfoWrapperPass &TLI) {

  // sigh... do this check earlier to stop an assertion in LLVM from
  // firing
  if (srcFn->isVarArg()) {
    *out << "\nERROR: varargs not supported\n\n";
    exit(-1);
  }

  // this is arbitrary assembly that ends up in the backend's output, and it
  // can define or change symbols that the function uses
  if (!srcModule->getModuleInlineAsm().empty()) {
    *out << "\nERROR: module-level inline asm not supported\n\n";
    exit(-1);
  }

  // coroutine intrinsics are normally lowered by the coroutine passes,
  // which we don't run; letting them reach codegen crashes LLVM
  if (srcFn->isPresplitCoroutine()) {
    *out << "\nERROR: coroutines not supported\n\n";
    exit(-1);
  }
  for (auto &I : llvm::instructions(*srcFn))
    if (auto *CB = llvm::dyn_cast<llvm::CallBase>(&I))
      if (auto *Callee = CB->getCalledFunction())
        if (Callee->getName().starts_with("llvm.coro.")) {
          *out << "\nERROR: coroutine intrinsics not supported\n\n";
          exit(-1);
        }

  // the lifter models one calling convention and one machine per target,
  // so reject a subtarget that llc would compile for differently. this is
  // the subtarget for srcFn, after main() put -mcpu, -mattr, and
  // -target-abi on it. with -asm-input the user is acting as the backend,
  // so they may give whatever assembly they like, and these checks are
  // skipped; the lifter still interprets it in terms of its one model
  if (opt_asm_input == "") {
    auto *STI = TM->getSubtargetImpl(*srcFn);
    if (TM->getTargetTriple().getArch() == llvm::Triple::riscv64) {
      auto &RSTI = *static_cast<const llvm::RISCVSubtarget *>(STI);
      // the ABI comes from -target-abi or the "target-abi" module flag if
      // given, and otherwise from the features: without D it is LP64
      if (RSTI.getTargetABI() != llvm::RISCVABI::ABI::LP64D) {
        *out << "\nERROR: only the LP64D ABI is supported; use "
                "-target-abi=lp64d with the D extension\n\n";
        exit(-1);
      }
      // the lifter's VLEN is 64 * vscale (see riscv2llvm::platformInit()).
      // a vscale that the user chose has to be one that the code generator
      // allows for; getVScales() only chooses such ones
      if (opt_single_vscale.getNumOccurrences() && RSTI.hasVInstructions()) {
        uint64_t VLEN = 64 * (uint64_t)opt_single_vscale;
        unsigned Min = RSTI.getRealMinVLen(), Max = RSTI.getRealMaxVLen();
        if (VLEN < Min || VLEN > Max) {
          *out << "\nERROR: the lifter models VLEN = " << VLEN
               << " (64 * vscale), but the subtarget has " << Min
               << " <= VLEN <= " << Max
               << "; choose a matching -single-vscale\n\n";
          exit(-1);
        }
      }
    } else {
      // without FP the floating-point and vector arguments go in GPRs
      // (a soft-float ABI), and without NEON vectors are passed
      // differently; the lifter assumes both
      if (!STI->checkFeatures("+fp-armv8,+neon")) {
        *out << "\nERROR: only AArch64 targets with FP and NEON are "
                "supported\n\n";
        exit(-1);
      }
    }
  }

  const auto vscales = getVScales(*srcFn);
  setVScale(vscales[0]);

  // Alive2's type conversion rejects these without saying why, which
  // leaves only "Fatal error, exiting"; catch them here to give a reason.
  // Some types also crash llc, so they must be caught before codegen,
  // which runs before the lifter's own checks.
  {
    // without Zvfbfmin, llc aborts on scalable vectors of bfloat too
    bool rvvBF16 = false;
    // main() has already put -mcpu and -mattr on the function's
    // attributes, so this is the subtarget that llc compiles it for
    if (TM->getTargetTriple().getArch() == llvm::Triple::riscv64)
      rvvBF16 = TM->getSubtargetImpl(*srcFn)->checkFeatures("+zvfbfmin");
    std::function<const char *(llvm::Type *)> badType =
        [&](llvm::Type *T) -> const char * {
      if (auto *PT = llvm::dyn_cast<llvm::PointerType>(T))
        return PT->getAddressSpace() != 0
                   ? "pointers in non-zero address spaces not supported"
                   : nullptr;
      // RVV with RVA23U64 has no legal scalable vectors of these, and llc
      // aborts trying to scalarize them. bfloat ones are legal with
      // Zvfbfmin. This includes vectors that only
      // appear inside an aggregate, such as a struct that is just loaded
      // and stored. With -asm-input there is no codegen to protect.
      if (auto *SVT = llvm::dyn_cast<llvm::ScalableVectorType>(T);
          SVT && TM->getTargetTriple().getArch() == llvm::Triple::riscv64 &&
          opt_asm_input == "") {
        auto *Elt = SVT->getElementType();
        if (auto *IT = llvm::dyn_cast<llvm::IntegerType>(Elt)) {
          unsigned W = IT->getBitWidth();
          if (W != 1 && W != 8 && W != 16 && W != 32 && W != 64)
            return "scalable vectors of integers other than i1, i8, i16, "
                   "i32, and i64 are not supported";
        } else if (Elt->isBFloatTy() && !rvvBF16) {
          // same wording as the lifter's checkVectorElt()
          return "vectors of bfloat need Zvfbfmin, which RVA23U64 does not "
                 "include";
        } else if (Elt->isFloatingPointTy() && !Elt->isHalfTy() &&
                   !Elt->isBFloatTy() && !Elt->isFloatTy() &&
                   !Elt->isDoubleTy()) {
          return "only vectors of integers, half, bfloat, float, and double "
                 "are supported";
        }
      }
      if (auto *ST = llvm::dyn_cast<llvm::StructType>(T); ST && ST->isOpaque())
        return nullptr;
      for (auto *Sub : T->subtypes())
        if (auto *msg = badType(Sub))
          return msg;
      return nullptr;
    };
    auto check = [&](llvm::Type *T) {
      if (auto *msg = badType(T)) {
        *out << "\nERROR: " << msg << "\n\n";
        exit(-1);
      }
    };
    check(srcFn->getFunctionType());
    for (auto &I : llvm::instructions(*srcFn)) {
      check(I.getType());
      for (auto &Op : I.operands())
        check(Op->getType());
    }

    // SVE isn't modeled, and at our generic AArch64 target llc aborts on
    // any scalable vector it has to lower, and on llvm.vscale. Unused
    // scalable arguments get through codegen; the calling convention model
    // rejects them with a more specific message, so only the body is
    // checked here. With -asm-input there is no codegen to protect.
    if (TM->getTargetTriple().getArch() == llvm::Triple::aarch64 &&
        opt_asm_input == "") {
      for (auto &I : llvm::instructions(*srcFn)) {
        if (usesVScale(I)) {
          *out << "\nERROR: scalable vectors and llvm.vscale are not supported "
                  "on AArch64 (SVE is not modeled)\n\n";
          exit(-1);
        }
      }
    }
  }

  // thread-local variables that the function can reach, directly, through
  // a constant expression, or through another global's initializer; ones
  // that only other functions use don't matter, since their bodies are
  // deleted below
  {
    llvm::SmallPtrSet<const llvm::Constant *, 16> seen;
    llvm::SmallVector<const llvm::Constant *, 16> work;
    for (auto &I : llvm::instructions(*srcFn))
      for (auto &Op : I.operands())
        if (auto *C = llvm::dyn_cast<llvm::Constant>(Op))
          work.push_back(C);
    while (!work.empty()) {
      auto *C = work.pop_back_val();
      if (!seen.insert(C).second)
        continue;
      if (auto *GV = llvm::dyn_cast<llvm::GlobalValue>(C)) {
        if (GV->isThreadLocal()) {
          *out << "\nERROR: thread_local not supported\n\n";
          exit(-1);
        }
        if (auto *Var = llvm::dyn_cast<llvm::GlobalVariable>(GV);
            Var && Var->hasInitializer())
          work.push_back(Var->getInitializer());
        else if (auto *GA = llvm::dyn_cast<llvm::GlobalAlias>(GV))
          work.push_back(GA->getAliasee());
        continue;
      }
      for (auto &Op : C->operands())
        if (auto *Sub = llvm::dyn_cast<llvm::Constant>(Op))
          work.push_back(Sub);
    }
  }

  {
    // let's not even bother if Alive2 can't process our function

    // Alive2 can't use these, so drop them; each removal only makes the
    // source more defined, which is sound, but the user should know that
    // the stripped facts are not being checked
    bool strippedTBAA = false, strippedScopes = false;
    auto Pred = [&](unsigned MDKind, llvm::MDNode *Node) {
      if (MDKind == llvm::LLVMContext::MD_tbaa ||
          MDKind == llvm::LLVMContext::MD_tbaa_struct) {
        strippedTBAA = true;
        return true;
      }
      if (MDKind == llvm::LLVMContext::MD_alias_scope ||
          MDKind == llvm::LLVMContext::MD_noalias) {
        strippedScopes = true;
        return true;
      }
      return false;
    };
    for (auto &bb : *srcFn)
      for (auto &i : bb)
        i.eraseMetadataIf(Pred);
    if (strippedTBAA)
      *out << "WARNING: removed !tbaa and !tbaa.struct metadata from the "
              "source function\n";
    if (strippedScopes)
      *out << "WARNING: removed !noalias and !alias.scope metadata from the "
              "source function\n";

    // Alive2 doesn't support noalias on a definition's parameters
    for (auto &arg : srcFn->args()) {
      if (arg.hasNoAliasAttr()) {
        arg.removeAttr(llvm::Attribute::NoAlias);
        *out << "WARNING: removed noalias from parameter " << arg.getArgNo()
             << " of the source function\n";
      }
    }

    // llvm2alive cannot read callbr. Inline asm goto is rewritten by the
    // lifter after codegen, and compareFunctions checks the rewritten IR.
    bool hasAsmGoto = llvm::any_of(llvm::instructions(*srcFn), [](auto &i) {
      auto *cb = llvm::dyn_cast<llvm::CallBrInst>(&i);
      return cb && cb->isInlineAsm();
    });
    if (!hasAsmGoto &&
        !llvm2alive(*srcFn, TLI.getTLI(*srcFn), /*isSrc=*/true)) {
      *out << "Fatal error, exiting\n";
      exit(-1);
    }
  }

  // nuke the rest of the functions in the module -- no need to
  // generate and then parse assembly that we don't care about
  for (auto &F : *srcModule) {
    if (&F != srcFn && !F.isDeclaration())
      F.deleteBody();
  }

  // aliases and ifuncs must point at definitions, so any that now
  // point at a declaration become external declarations themselves;
  // otherwise the module fails verification during codegen
  auto replaceWithDecl = [&](llvm::GlobalValue &GV, llvm::Type *valTy) {
    std::string name = GV.getName().str();
    GV.setName("");
    llvm::GlobalValue *decl;
    if (auto *FT = llvm::dyn_cast<llvm::FunctionType>(valTy))
      decl = llvm::Function::Create(FT, llvm::GlobalValue::ExternalLinkage,
                                    GV.getAddressSpace(), name, srcModule);
    else
      decl = new llvm::GlobalVariable(
          *srcModule, valTy, /*isConstant=*/false,
          llvm::GlobalValue::ExternalLinkage, nullptr, name, nullptr,
          llvm::GlobalValue::NotThreadLocal, GV.getAddressSpace());
    GV.replaceAllUsesWith(decl);
  };
  llvm::SmallVector<llvm::GlobalValue *, 8> dead;
  // ifuncs first: an alias may point at an ifunc we replace
  for (auto &GI : srcModule->ifuncs()) {
    auto *R = GI.getResolverFunction();
    if (!R || R->isDeclaration()) {
      replaceWithDecl(GI, GI.getValueType());
      dead.push_back(&GI);
    }
  }
  for (auto &GA : srcModule->aliases()) {
    auto *GO = GA.getAliaseeObject();
    if (!GO || GO->isDeclaration()) {
      replaceWithDecl(GA, GA.getValueType());
      dead.push_back(&GA);
    }
  }
  for (auto *GV : dead)
    GV->eraseFromParent();

  if (test_replace_ptrtoint) {
    llvm::raw_os_ostream streamWrapper(*out);
    RoundTripRewriter(*srcFn).run();
    srcFn->print(streamWrapper);
    streamWrapper.flush();
    exit(0);
  }

  unique_ptr<llvm::MemoryBuffer> AsmBuffer;
  // stack frame size from the code generator; not available when the
  // assembly comes from a file
  std::optional<uint64_t> frameBytes;
  std::unordered_map<unsigned, llvm::Instruction *> lineMap;
  // name unnamed globals before codegen, so the assembly uses our names
  lifter::nameGlobals(srcModule);
  // Handwritten assembly can use .loc to identify source calls too.
  lifter::addDebugInfo(srcFn, lineMap);
  if (opt_asm_input == "") {
    std::map<std::string, uint64_t> frameSizes;
    AsmBuffer = lifter::generateAsm(*srcModule, *TM, &frameSizes);
    if (auto it = frameSizes.find(srcFn->getName().str());
        it != frameSizes.end())
      frameBytes = it->second;
  } else {
    AsmBuffer = ExitOnErr(llvm::errorOrToExpected(
        llvm::MemoryBuffer::getFileOrSTDIN(opt_asm_input)));
  }

  if (opt_asm_output != "") {
    std::error_code EC;
    llvm::raw_fd_ostream asm_file(opt_asm_output, EC);
    if (EC)
      llvm::report_fatal_error("Couldn't open output file, exiting");
    asm_file << AsmBuffer->getBuffer();
  }

  *out << "\n\n------------ Assembly: ------------\n\n";
  printAsm(AsmBuffer->getBuffer());
  *out << "-------------" << std::endl;

  // the lifter needs a concrete VLEN, so each vscale has its own lifted
  // code, which is verified before going on to the next vscale. the
  // assembly doesn't depend on which vscales we check
  bool srcUsesVScale = usesVScale(*srcFn);
  bool multi = vscales.size() > 1;
  MultiVScaleVerifier multiVerifier(verifier);
  // cloned modules have to outlive any use of their functions
  vector<unique_ptr<llvm::Module>> clones;

  for (auto vscale : vscales) {
    setVScale(vscale);

    // lifting changes the source function, so work on a copy if it may be
    // needed again
    auto *fn = srcFn;
    auto lines = lineMap;
    if (multi) {
      llvm::ValueToValueMapTy VMap;
      clones.push_back(llvm::CloneModule(*srcModule, VMap));
      fn = llvm::cast<llvm::Function>(VMap[srcFn]);
      for (auto &[line, inst] : lines)
        inst = llvm::cast<llvm::Instruction>(VMap[inst]);
    }

    auto [F1, F2, usesVLEN] = lifter::liftFunc(
        fn, llvm::MemoryBuffer::getMemBufferCopy(AsmBuffer->getBuffer()),
        lines, opt_optimize_tgt, out, *TM, frameBytes,
        /*handwrittenAsm=*/opt_asm_input != "");

    // one check covers every vscale if neither side depends on it
    if (!usesVLEN && !srcUsesVScale)
      multi = false;

    RoundTripRewriter(*F2).run();

    // after every change to the lifted code, so that this is what gets
    // verified
    if (save_lifted_ir) {
      std::filesystem::path p{(string)opt_file};
      p.replace_extension(
          (multi ? ".vscale" + to_string(vscale) : string()) + ".lifted.ll");
      ofstream of(p);
      of << lifter::moduleToString(F2->getParent());
      of.close();
    }

    if (opt_skip_verification) {
      // without verification, the lifted code is the only useful output;
      // non-terse mode already shows it in the lifter's trace
      if (opt_terse) {
        *out << "\n------------ Lifted IR";
        if (multi)
          *out << " (vscale = " << vscale << ")";
        *out << ": ------------\n\n"
             << lifter::moduleToString(F2->getParent()) << "-------------"
             << std::endl;
      }
    } else if (!multi) {
      verifier.compareFunctions(*F1, *F2);
    } else if (!multiVerifier.add(*F1, *F2, vscale)) {
      break;
    }

    if (!multi)
      break;
  }

  if (multi && !opt_skip_verification && !multiVerifier.hadError())
    multiVerifier.finish();

  lifter::debug() << "done comparing functions\n";
  out->flush();
}

// like llc, handle "help" given as the CPU, tuning CPU, or a feature by
// listing the target's CPUs and features. returns false if it wasn't given
bool printTargetHelp() {
  auto &LibOpts = lifter::libraryOptions();
  auto CPU = llvm::codegen::getCPUStr(LibOpts);
  if (llvm::codegen::getTuneCPUStr(LibOpts) == "help")
    CPU = "help";
  if (CPU != "help" &&
      !llvm::is_contained(llvm::codegen::getMAttrs(LibOpts), "help"))
    return false;

  llvm::Triple TT(opt_mtriple.empty() ? llvm::sys::getDefaultTargetTriple()
                                      : llvm::Triple::normalize(opt_mtriple));
  string Error;
  auto *Target = llvm::TargetRegistry::lookupTarget(
      llvm::codegen::getMArch(LibOpts), TT, Error);
  if (!Target) {
    cerr << "ERROR: " << Error << "\n";
    exit(-1);
  }
  // creating the subtarget prints the list
  unique_ptr<llvm::MCSubtargetInfo> STI(Target->createMCSubtargetInfo(
      TT, CPU, llvm::codegen::getFeaturesStr(LibOpts)));
  return true;
}

// reads the source module, choosing the target and creating TM on the way,
// exactly as llc does; see compileModule() in llvm/tools/llc/llc.cpp:
//  - -mtriple overrides the module's triple, and with neither, the
//    default triple is used
//  - -march picks the backend by name and overrides the triple's
//    architecture
//  - the data layout comes from the triple (and the ABI); the module's
//    own data layout is ignored. it must be in place before the parser
//    reaches the functions, since the parser uses it to fill in the
//    alignment of any load, store, etc. that doesn't give one
unique_ptr<llvm::Module> readSource(llvm::LLVMContext &Context) {
  auto OptLevel = llvm::CodeGenOpt::parseLevel(opt_O);
  if (!OptLevel) {
    cerr << "ERROR: invalid optimization level.\n";
    exit(-1);
  }

  auto chooseTarget = [&](llvm::StringRef ModuleTriple,
                          llvm::StringRef) -> optional<string> {
    llvm::Triple TT(opt_mtriple.empty() ? ModuleTriple.str()
                                        : llvm::Triple::normalize(opt_mtriple));
    if (TT.getTriple().empty())
      TT = llvm::Triple(llvm::sys::getDefaultTargetTriple());
    auto ETM = llvm::codegen::createTargetMachineForTriple(
        lifter::libraryOptions(), TT, *OptLevel);
    if (!ETM) {
      cerr << "ERROR: " << llvm::toString(ETM.takeError()) << "\n";
      exit(-1);
    }
    TM = std::move(*ETM);
    return TM->createDataLayout().getStringRepresentation();
  };

  llvm::SMDiagnostic Diag;
  auto M = llvm::parseIRFile(opt_file, Diag, Context,
                             llvm::ParserCallbacks(chooseTarget));
  if (!M) {
    Diag.print("backend-tv", llvm::errs());
    cerr << "Could not read bitcode from '" << opt_file << "'\n";
    exit(-1);
  }
  // -march may have changed the architecture
  M->setTargetTriple(TM->getTargetTriple());

  if (llvm::verifyModule(*M, &llvm::errs())) {
    cerr << "ERROR: input module cannot be verified\n";
    exit(-1);
  }
  return M;
}

} // anonymous namespace

unique_ptr<Cache> cache;

int main(int argc, char **argv) {

  llvm::InitLLVM X(argc, argv);
  llvm::EnableDebugBuffering = true;
  llvm::LLVMContext Context;

  std::string Usage =
      R"EOF(Alive2-based backend translation validator:
version )EOF";
  Usage += alive_version;
  Usage += R"EOF(
see backend-tv --version for LLVM version info.

This program checks LLVM's code generator for one function. It takes
an LLVM IR file (.bc or .ll) as its command-line argument, or reads
the IR from stdin if there is no argument or it is "-", compiles
the function named by -fn (by default, the first function defined in
the file) to AArch64 or 64-bit RISC-V assembly, lifts that assembly
back into LLVM IR, and uses Alive2 to check that the lifted code
refines the original function. With -asm-input, the assembly is read
from a file instead of being generated, so that hand-written or
modified assembly can be checked against the IR.

The target is chosen as llc chooses it, and the llc flags that select
it should more or less work the same way here: -mtriple overrides the
module's target triple (with neither, LLVM's default triple is used),
-march overrides the triple's architecture, and -mcpu, -mattr,
-mtune, -target-abi, -code-model, and the rest of llc's code
generation flags apply as they do in llc. Apart from -mtriple and -O
(the code generator's optimization level, -O2 by default, as in llc),
these flags are not listed below; see llc --help for them.

The lifter models AArch64 with FP and NEON under AAPCS64, and RV64
with the LP64D ABI, on ELF targets; other targets and subtargets are
rejected. For RISC-V vectors, VLEN is 64 * vscale. Code that depends on
it is lifted and checked at one vscale after another: by default, the 3
smallest powers of two that the source function and the subtarget
support, starting at 2; with -max-vscale, all of them up to that one; and
with -single-vscale, only that one.
)EOF";

  LLVMInitializeAArch64TargetInfo();
  LLVMInitializeAArch64Target();
  LLVMInitializeAArch64TargetMC();
  LLVMInitializeAArch64AsmParser();
  LLVMInitializeAArch64AsmPrinter();
  LLVMInitializeRISCVTargetInfo();
  LLVMInitializeRISCVTarget();
  LLVMInitializeRISCVTargetMC();
  LLVMInitializeRISCVAsmParser();
  LLVMInitializeRISCVAsmPrinter();

  llvm::cl::HideUnrelatedOptions(alive_cmdargs);
  // TEMPORARY, TO BE REMOVED along with expandTemporaryBackendOption()
  static const vector<string> args = expandTemporaryBackendOption(argc, argv);
  vector<const char *> argPtrs;
  for (auto &arg : args)
    argPtrs.push_back(arg.c_str());

  // llc's codegen flags, which include the MC ones
  llvm::cl::parseCommandLineOptions(lifter::libraryOptions(),
                                    llvm::codegen::getToolOptions(), argPtrs,
                                    Usage);
  // LLVM reads some of those flags through the context, such as when
  // codegen::setFunctionAttributes() puts them on the functions
  Context.setLibraryOptions(lifter::libraryOptions());

  if (printTargetHelp())
    return 0;

  if (opt_file == "-" && opt_asm_input == "-") {
    cerr << "ERROR: the LLVM IR and the assembly can't both come from stdin\n";
    return -1;
  }

  auto srcModule = readSource(Context);

#define ARGS_MODULE_VAR srcModule
#include "llvm_util/cmd_args_def.h"

  if (has_max_vscale &&
      TM->getTargetTriple().getArch() != llvm::Triple::riscv64) {
    cerr << "ERROR: -max-vscale is only supported for RISC-V\n";
    exit(-1);
  }

  // the lifter's progress trace (lifted IR, stack frame and CFI notes)
  if (!opt_terse)
    lifter::debugOut = out;

  // if src is always UB we end up with weird effects such as targets
  // that never reach a return instruction. let's just weed these out
  // here.
  config::fail_if_src_is_ub = true;

  // turn on Alive2's asm-level memory model for the target; this
  // helps Alive2 deal more gracefully with the fact that integers and
  // pointers are freely mixed at the asm level, unlike in LLVM IR in
  // general
  config::tgt_is_asm = true;

  // undef is going away, we don't want to see bugs about it. NB: this
  // only matters for the source function -- the lifted target runs in
  // asm mode, which has no undef to begin with.
  config::disable_undef_input = true;

  // for now let's just avoid bugs coming from poison inputs;
  // separately, this flag means that memory passed to us will be
  // frozen. this is separate from the undef setting above -- they used
  // to share an #if 0, which silently turned undef inputs back on.
  //
  // NB: 47c25595 turned this off because it was producing false alarms,
  // and it is now back on without the underlying cause having been
  // identified. the checked-in tests/arm-tv suite behaves identically
  // either way, so the original alarms probably came from fuzzed inputs.
  // if they come back, start with Memory::mkCallState: the non-poison
  // axiom in Memory::mkNonlocalValAxioms is guarded by isSource(), so
  // post-call non-local memory is constrained in the source but not in
  // the lifted target, which is exactly the shape of a false alarm on
  // functions containing calls.
  //
  // NB: this assignment runs after cmd_args_def.h, so it overrides
  // --disable-poison-input.
  config::disable_poison_input = true;

  const llvm::Triple &TT = TM->getTargetTriple();
  if (TT.getArch() != llvm::Triple::aarch64 &&
      TT.getArch() != llvm::Triple::riscv64) {
    *out << "ERROR: Only aarch64 and riscv64 are supported, not '" << TT.str()
         << "'\n";
    exit(-1);
  }

  // llc accepts any OS and environment for these architectures, but the
  // lifter only models the ELF psABIs with 64-bit pointers: AAPCS64 and
  // the RISC-V psABI. Darwin's and Windows' calling conventions differ, and
  // their object formats aren't parsed; AArch64 ILP32 has 32-bit pointers.
  // with -asm-input the user is acting as the backend, so they are allowed
  // to give whatever target they like
  if (opt_asm_input != "") {
    // no checks
  } else if (!TT.isOSBinFormatELF() || TT.isOSDarwin() || TT.isOSWindows()) {
    *out << "ERROR: Only ELF targets with the standard psABI are supported, "
            "not '"
         << TT.str() << "'\n";
    exit(-1);
  } else if (TM->createDataLayout().getPointerSizeInBits(0) != 64) {
    *out << "ERROR: Only 64-bit pointers are supported, and '" << TT.str()
         << "' does not have them\n";
    exit(-1);
  }

  // the rest of the setup is also the same as llc's. -mcpu and -mtune apply
  // to functions without their own "target-cpu" and "tune-cpu"; -mattr is
  // appended to each function's "target-features", so on a conflict the
  // command line wins
  auto &LibOpts = lifter::libraryOptions();
  if (!llvm::codegen::getExplicitCodeModel(LibOpts))
    if (auto CM = srcModule->getCodeModel())
      TM->setCodeModel(*CM);
  if (auto LDT = llvm::codegen::getExplicitLargeDataThreshold(LibOpts))
    TM->setLargeDataThreshold(*LDT);

  llvm::codegen::setFunctionAttributes(*srcModule,
                                       llvm::codegen::getCPUStr(LibOpts),
                                       llvm::codegen::getFeaturesStr(LibOpts),
                                       llvm::codegen::getTuneCPUStr(LibOpts));

  auto &DL = srcModule.get()->getDataLayout();
  llvm::Triple targetTriple(srcModule.get()->getTargetTriple());
  llvm::TargetLibraryInfoWrapperPass TLI(targetTriple);

  llvm_util::initializer llvm_util_init(*out, DL);
  smt::smt_initializer smt_init;
  Verifier verifier(TLI, smt_init, *out);
  verifier.always_verify = opt_always_verify;
  verifier.print_dot = opt_print_dot;
  verifier.bidirectional = opt_bidirectional;

  if (opt_fn != "") {
    auto *srcFn = findFunction(*srcModule, opt_fn);
    if (srcFn == nullptr) {
      *out << "ERROR: Couldn't find function to verify\n";
      exit(-1);
    }
    doit(srcModule.get(), srcFn, verifier, TLI);
  } else {
    for (auto &srcFn : *srcModule.get()) {
      if (srcFn.isDeclaration())
        continue;
      doit(srcModule.get(), &srcFn, verifier, TLI);
      break;
    }
  }

  *out << "Summary:\n"
          "  "
       << verifier.num_correct
       << " correct transformations\n"
          "  "
       << verifier.num_unsound
       << " incorrect transformations\n"
          "  "
       << verifier.num_failed
       << " failed-to-prove transformations\n"
          "  "
       << verifier.num_errors << " Alive2 errors\n";

  if (opt_smt_stats)
    smt::solver_print_stats(*out);

  smt_init.reset();

  if (opt_alias_stats)
    IR::Memory::printAliasStats(*out);

  return verifier.num_errors > 0;
}
