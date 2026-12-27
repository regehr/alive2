#pragma once

#include "llvm/ADT/StringMap.h"
#include "llvm/CodeGen/TargetSubtargetInfo.h"
#include "llvm/IR/Constants.h"
#include "llvm/IR/Function.h"
#include "llvm/IR/Instructions.h"
#include "llvm/IR/Intrinsics.h"
#include "llvm/IR/Module.h"
#include "llvm/IR/Value.h"
#include "llvm/IR/ValueHandle.h"
#include "llvm/MC/MCAsmInfo.h"
#include "llvm/MC/MCCodeEmitter.h"
#include "llvm/MC/MCContext.h"
#include "llvm/MC/MCInst.h"
#include "llvm/MC/MCInstPrinter.h"
#include "llvm/MC/MCInstrAnalysis.h"
#include "llvm/MC/MCRegisterInfo.h"
#include "llvm/MC/MCSubtargetInfo.h"
#include "llvm/MC/MCTargetOptions.h"
#include "llvm/Support/ErrorHandling.h"
#include "llvm/Support/SourceMgr.h"
#include "llvm/Target/TargetMachine.h"
#include <cstdint>
#include <set>
#include <sstream>

#include "backend_tv/abi.h"
#include "backend_tv/lifter.h"
#include "backend_tv/streamerwrapper.h"

namespace lifter {

class MCFunction;
class MCBasicBlock;

// the encoding of a floating-point value. IEEE covers binary16/32/64/128,
// which the width picks among; BFloat is bfloat16
enum class FPFormat { IEEE, BFloat };

/*
 * target-independent machinery for lifting machine code to LLVM IR: the
 * MC-layer plumbing, the assembly-to-MCFunction parse, lazy lifting of
 * globals, source-function vetting, and a large library of IR
 * construction helpers. concrete backends derive from this and supply
 * the per-backend hooks at the bottom of the class.
 *
 * this class deliberately knows nothing about ASLP. the ASLP semantics
 * server is an AArch64-only accelerator; the adapter that exposes a
 * lifter to it lives in aslp_adapter.h.
 */
class mc2llvm {
public:
  // the target machine the source was compiled with, set up the way llc
  // does it (see backend-tv.cpp). it decides the triple, and through
  // getSubtargetImpl(), the CPU and features the assembly is parsed with
  llvm::TargetMachine &TM;
  llvm::Triple TT;
  const llvm::Target *Targ{nullptr};
  llvm::SourceMgr SrcMgr;
  llvm::Module *LiftedModule{nullptr};
  llvm::LLVMContext &Ctx;
  llvm::Function *srcFn{nullptr};
  llvm::Function *liftedFn{nullptr};
  MCBasicBlock *MCBB{nullptr};
  llvm::BasicBlock *LLVMBB{nullptr};
  llvm::MCInstPrinter *InstPrinter{nullptr};
  llvm::MCInst *CurInst{nullptr};
  unsigned asmInstNum{0}, llvmInstNum{0};
  std::map<unsigned, llvm::Value *> RegFile;
  // the lifted block for each MC basic block, by the MC block's name;
  // filled in by createBlocks()
  llvm::StringMap<llvm::BasicBlock *> BBsByName;
  llvm::Value *stackMem{nullptr};
  std::unordered_map<std::string, llvm::Constant *> LLVMglobals;
  // register values on function entry, kept so we can check that
  // callee-saved registers were restored; both supported backends have 32
  // general-purpose registers
  llvm::Value *initialSP{nullptr}, *initialReg[32]{nullptr};
  llvm::Function *assertDecl{nullptr};
  // what llc compiled srcFn for, which the assembly is parsed with: the
  // function's own "target-cpu" and "target-features" if it has them,
  // otherwise the target machine's. AArch64 assembly says nothing about the
  // extensions it uses, unlike RISC-V's .option arch, so without these the
  // parser rejects, e.g., a crc32b from a function with "+crc". declared
  // before STI, which is built from them
  std::string FnCPU, FnFeatures;
  std::unique_ptr<llvm::MCSubtargetInfo> STI;
  std::unique_ptr<llvm::MCInstrAnalysis> IA;
  const llvm::DataLayout &DL;
  std::unique_ptr<llvm::MCInstrInfo> MCII;
  std::unique_ptr<llvm::MCRegisterInfo> MRI;
  llvm::MCTargetOptions MCOptions;
  std::unique_ptr<llvm::MCAsmInfo> MAI;
  std::unique_ptr<llvm::MCContext> MCCtx;
  std::unique_ptr<llvm::MCCodeEmitter> MCE;
  std::unique_ptr<MCStreamerWrapper> Str;
  std::unique_ptr<llvm::MemoryBuffer> MB;
  long totalAllocas{0};
  std::unordered_map<unsigned, llvm::Instruction *> &lineMap;
  std::ostream *out;
  llvm::Function *myAlloc{nullptr};
  llvm::WeakTrackingVH myAllocVH{nullptr};
  llvm::Constant *stackSize{nullptr};
  std::map<unsigned, llvm::WeakTrackingVH> unknownIntDecls;
  std::map<unsigned, llvm::WeakTrackingVH> integerABICheckDecls;

  const uint16_t NO_SPECIFIER = 0xfff;

  // the assembly came from the user (--asm-input), not from llc
  bool handwrittenAsm{false};

  // the pass pipeline used to optimize lifted code
  std::string optimizeTgt{"O3"};

  // true when this lifter is turning a source-side inline asm block into
  // a helper function, rather than lifting the whole target function. in
  // this mode, symbols resolve to declarations of the source module's
  // globals, which are mapped back onto the real thing when the helper is
  // moved into the source module
  bool inlineAsmMode{false};

  // amount of stack available for use by the lifted function, in bytes:
  // the frame size reported by the code generator (codegenFrameBytes)
  // when we have it, otherwise the frame depth worked out from the CFA
  // directives (see frameDepthFromCFI()), or else fallbackStackBytes. set
  // in run(), once the assembly is parsed
  uint64_t stackBytes{0};
  // the function's stack frame size as computed by the code generator,
  // or nullopt if it wasn't available (assembly from a file) or isn't a
  // compile-time constant (scalable or variable-sized stack objects)
  std::optional<uint64_t> codegenFrameBytes;
  static constexpr uint64_t fallbackStackBytes = 2048;
  // Maximum scratch requirement of any source-side inline asm block.
  uint64_t inlineAsmStackBytes{0};

  // size of the function's incoming stack argument area, which starts at the
  // entry SP. the stack block ends right after it: what's above belongs to
  // the caller, and accessing it is UB. set by checkSupport(); a source-side
  // inline asm block has no such area
  uint64_t incomingArgBytes{0};

  mc2llvm(llvm::Function *srcFn, std::unique_ptr<llvm::MemoryBuffer> MB,
          std::unordered_map<unsigned, llvm::Instruction *> &lineMap,
          std::ostream *out, llvm::TargetMachine &TM)
      : TM{TM}, TT{TM.getTargetTriple()}, Targ{&TM.getTarget()},
        LiftedModule{new llvm::Module("LiftedModule", srcFn->getContext())},
        Ctx{srcFn->getContext()}, srcFn{srcFn},
        FnCPU{TM.getSubtargetImpl(*srcFn)->getCPU()},
        FnFeatures{TM.getSubtargetImpl(*srcFn)->getFeatureString()},
        STI{Targ->createMCSubtargetInfo(TT, FnCPU, FnFeatures)},
        DL{srcFn->getParent()->getDataLayout()},
        MCII{Targ->createMCInstrInfo()}, MRI{Targ->createMCRegInfo(TT)},
        MCOptions{lifter::getMCTargetOptions()},
        MAI{Targ->createMCAsmInfo(*MRI, TT, MCOptions)},
        MCCtx{std::make_unique<llvm::MCContext>(TT, *MAI, *MRI, *STI, &SrcMgr)},
        MCE{Targ->createMCCodeEmitter(*MCII.get(), *MCCtx.get())},
        MB{std::move(MB)}, lineMap{lineMap}, out{out} {}

  // lifters are owned and destroyed through mc2llvm pointers
  virtual ~mc2llvm() = default;

  // these are ones that the backend adds to tgt, even when they don't
  // appear at all in src
  const std::unordered_map<std::string, std::string> intrinsic_names = {
      // memory
      {"memcpy", "llvm.memcpy.p0.p0.i64"},
      {"memset", "llvm.memset.p0.i64"},
      {"memmove", "llvm.memmove.p0.p0.i64"},
      {"__llvm_memset_element_unordered_atomic_16",
       "llvm.memset.element.unordered.atomic.p0.i32"}, // FIXME

      // FP
      {"cosf", "llvm.cos.f32"},
      {"coshf", "llvm.cosh.f32"},
      {"powf", "llvm.pow.f32"},
      {"pow", "llvm.pow.f64"},
      {"expf", "llvm.exp.f32"},
      {"exp", "llvm.exp.f64"},
      {"exp10f", "llvm.exp10.f32"},
      {"exp10", "llvm.exp10.f64"},

      {"ldexpf", "llvm.ldexp.f32.i32"},
  };

  // the intrinsics that intrinsic_names maps to, with their overload types.
  // the source may use only a different overload: llvm.memcpy.p0.p0.i32 also
  // becomes a call to memcpy, and a vector llvm.exp becomes calls to expf. so
  // when the source doesn't declare the one we need, lazyAddGlobal() does
  const std::unordered_map<std::string, std::vector<llvm::Type *>>
      implicit_intrinsics = [this] {
        auto *ptr = llvm::PointerType::get(Ctx, 0);
        auto *i32 = llvm::Type::getInt32Ty(Ctx);
        auto *i64 = llvm::Type::getInt64Ty(Ctx);
        auto *f32 = llvm::Type::getFloatTy(Ctx);
        auto *f64 = llvm::Type::getDoubleTy(Ctx);
        return std::unordered_map<std::string, std::vector<llvm::Type *>>{
            {"llvm.memcpy.p0.p0.i64", {ptr, ptr, i64}},
            {"llvm.memmove.p0.p0.i64", {ptr, ptr, i64}},
            {"llvm.memset.p0.i64", {ptr, i64}},
            {"llvm.cos.f32", {f32}},
            {"llvm.cosh.f32", {f32}},
            {"llvm.pow.f32", {f32}},
            {"llvm.pow.f64", {f64}},
            {"llvm.exp.f32", {f32}},
            {"llvm.exp.f64", {f64}},
            {"llvm.exp10.f32", {f32}},
            {"llvm.exp10.f64", {f64}},
            {"llvm.ldexp.f32.i32", {f32, i32}},
        };
      }();

  std::map<std::string, unsigned> encodingCounts;

  struct deferredGlobal {
    std::string name;
    llvm::GlobalVariable *val;
  };
  std::vector<deferredGlobal> deferredGlobs;

  int64_t getImm(int idx) {
    return CurInst->getOperand(idx).getImm();
  }

  llvm::Function *copyFunctionToTarget(llvm::Function *f,
                                       const llvm::Twine &name);
  // exit with an error if .set or similar gives this symbol a value
  void rejectAssignedSymbol(const std::string &name);
  llvm::Constant *lazyAddGlobal(std::string newGlobal);

  // create lifted globals only on demand -- saves time and clutter for
  // large modules
  llvm::Constant *lookupGlobal(const std::string &nm);

  /*
   * code addresses. the address of each of the function's code labels is
   * codeBase + its offset in the layout the streamer worked out (see
   * MCFunction::labelOffsets). codeBase is an unknown value, shaped to
   * wherever the code model allows the code to be (see getCodeBase()), so
   * that whatever depends on where the code is placed gets checked for
   * every placement
   */
  llvm::Value *codeBase{nullptr};
  llvm::Value *getCodeBase();

  // the value of an expression over code labels: k + n * codeBase
  struct CodeValue {
    uint64_t k;
    int64_t n;
  };
  CodeValue evalCodeExpr(const llvm::MCExpr *E);
  [[noreturn]] void codeExprError(const llvm::MCExpr *E,
                                  const std::string &why);
  void checkCodeValueFits(const LabelExpr &le, CodeValue v);

  // a global from the assembly whose contents depend on codeBase, such as
  // a jump table of absolute addresses, can't have a constant
  // initializer. it's lifted as a local instead, filled in on entry to
  // the function; these are those, by demangled name
  llvm::StringMap<llvm::Value *> codeTables;
  const MCGlobal *findMCGlobal(const std::string &name);
  bool dependsOnCodeBase(const MCGlobal &g);
  llvm::Value *createCodeTable(const MCGlobal &g);

  // the address of a symbol: a lifted global, or a code table
  llvm::Value *lookupSymbol(const std::string &nm);

  /*
   * jump tables. findDispatches() works out which indirect branches jump
   * through a jump table, with a forward dataflow over the machine code
   * that follows what each general-purpose register holds. it only
   * decides how a branch is lifted: liftDispatch() checks at run time
   * that the address jumped to is one of the table's labels, so a wrong
   * guess can't make a wrong program verify
   */
  struct JTVal {
    enum Kind {
      CodeAddr, // the address of a code label (AArch64 adr)
      Base,     // the address of global sym
      BasePlus, // the address of global sym, plus something
      Entry,    // a value loaded from global sym
      Target,   // a code address plus a value loaded from global sym
    } kind;
    std::string sym;
    bool operator==(const JTVal &) const = default;
  };
  // what's known about each register, by jtReg(); a register that isn't
  // here holds something else
  using JTState = std::map<unsigned, JTVal>;
  // the jump table that each dispatching indirect branch jumps through
  std::map<const llvm::MCInst *, std::string> dispatches;
  // for each jump table: its labels, one per address
  std::map<std::string, std::vector<std::string>> jumpTableLabels;
  void findDispatches();
  const std::vector<std::string> *getJumpTableLabels(const std::string &sym);
  void liftDispatch(llvm::Value *target, const std::string &sym);
  llvm::BasicBlock *badJumpBB{nullptr};

  // target hooks for findDispatches(): the register an instruction's
  // value is tracked under (e.g., an AArch64 W register's X register);
  // the register an indirect branch jumps through, if I is one that could
  // be a dispatch; and what I writes to a register, if anything tracked
  virtual unsigned jtReg(unsigned Reg) {
    return Reg;
  }
  virtual std::optional<unsigned> jtBranchReg(const llvm::MCInst &I) = 0;
  virtual std::optional<std::pair<unsigned, JTVal>>
  jtTransfer(const llvm::MCInst &I, const JTState &S) = 0;
  // the code address that a dispatch's target register holds: RV64's
  // jalr ignores bit 0
  virtual llvm::Value *jtBranchAddress(llvm::Value *target) {
    return target;
  }
  // the symbol an operand names, ignoring any specifier and constant
  // offset, or nothing; unlike decodeSymbolOperand(), never an error
  static std::optional<std::string> operandSymbol(const llvm::MCOperand &op);
  bool isCodeLabel(const std::string &name) {
    return Str->MF.labelOffsets.contains(name);
  }
  const JTVal *jtLookup(const JTState &S, unsigned Reg) {
    auto it = S.find(jtReg(Reg));
    return it == S.end() ? nullptr : &it->second;
  }

  // the block that the current block's unconditional jump goes to, or null
  // if the jump is a tail call; generateSuccessors() decides which it is
  llvm::BasicBlock *getBB(llvm::MCOperand &jmp_tgt) {
    assert(jmp_tgt.isExpr() && "[getBB] expected expression operand");
    assert(
        (jmp_tgt.getExpr()->getKind() == llvm::MCExpr::ExprKind::SymbolRef) &&
        "[getBB] expected symbol ref as jump operand");
    const llvm::MCSymbolRefExpr &SRE =
        cast<llvm::MCSymbolRefExpr>(*jmp_tgt.getExpr());
    auto name = SRE.getSymbol().getName();
    for (auto *succ : MCBB->getSuccs())
      if (succ->getName() == name)
        return getBBByName(name);
    return nullptr;
  }

  llvm::BasicBlock *getBBByName(llvm::StringRef name) {
    auto *bb = BBsByName.lookup(name);
    if (!bb)
      llvm_unreachable("basic block not found in getBBByName()");
    return bb;
  }

  // For a conditional branch whose target is operand op, returns the
  // block that is reached when the branch is taken, and the block that
  // is reached when it falls through. When the current machine block
  // has a single successor, both are that block.
  std::pair<llvm::BasicBlock *, llvm::BasicBlock *>
  getBranchTargetsOperand(int op);

  llvm::Constant *getUnsignedIntConst(uint64_t val, uint64_t bits) {
    return llvm::ConstantInt::get(Ctx, llvm::APInt(bits, val));
  }

  llvm::Constant *getAllOnesConst(uint64_t bits) {
    return llvm::ConstantInt::get(Ctx, llvm::APInt::getAllOnes(bits));
  }

  llvm::Constant *getSignedMaxConst(uint64_t bits) {
    return llvm::ConstantInt::get(Ctx, llvm::APInt::getSignedMaxValue(bits));
  }

  llvm::Constant *getSignedMinConst(uint64_t bits) {
    return llvm::ConstantInt::get(Ctx, llvm::APInt::getSignedMinValue(bits));
  }

  llvm::Constant *getAllOnesConst(llvm::Type *t) {
    int w = -1;
    if (auto *vTy = dyn_cast<llvm::VectorType>(t)) {
      auto *eTy = vTy->getElementType();
      w = getBitWidth(eTy);
    } else {
      w = getBitWidth(t);
    }
    return llvm::ConstantInt::get(t, llvm::APInt::getAllOnes(w));
  }

  llvm::Constant *getBoolConst(bool val) {
    return llvm::ConstantInt::get(Ctx, llvm::APInt(1, val ? 1 : 0));
  }

  llvm::Constant *getSignedIntConst(int64_t val, uint64_t bits) {
    return llvm::ConstantInt::get(Ctx, llvm::APInt(bits, val, /*signed=*/true));
  }

  llvm::VectorType *getVecTy(unsigned eltSize, unsigned numElts,
                             bool isFP = false, FPFormat fmt = FPFormat::IEEE) {
    llvm::Type *eTy;
    if (isFP) {
      eTy = getFPType(eltSize, fmt);
    } else {
      eTy = getIntTy(eltSize);
    }
    auto ec = llvm::ElementCount::getFixed(numElts);
    return llvm::VectorType::get(eTy, ec);
  }

  llvm::Constant *getUndefVec(unsigned numElts, unsigned eltSize) {
    auto eTy = getIntTy(eltSize);
    auto ec = llvm::ElementCount::getFixed(numElts);
    return llvm::ConstantVector::getSplat(ec, llvm::UndefValue::get(eTy));
  }

  llvm::Constant *getElemSplat(unsigned numElts, unsigned eltSize, uint64_t val,
                               bool isSigned = false) {
    auto ec = llvm::ElementCount::getFixed(numElts);
    return llvm::ConstantVector::getSplat(
        ec, llvm::ConstantInt::get(Ctx, llvm::APInt(eltSize, val, isSigned)));
  }

  llvm::Constant *getZeroFPVec(unsigned numElts, unsigned eltSize,
                               FPFormat fmt = FPFormat::IEEE) {
    assert(eltSize == 16 || eltSize == 32 || eltSize == 64);
    auto ec = llvm::ElementCount::getFixed(numElts);
    return llvm::ConstantVector::getSplat(
        ec, llvm::ConstantFP::get(getFPType(eltSize, fmt), 0.0));
  }

  llvm::Constant *getZeroIntVec(unsigned numElts, unsigned eltSize) {
    return getElemSplat(numElts, eltSize, 0);
  }

  llvm::Type *getIntTy(unsigned bits) {
    return llvm::Type::getIntNTy(Ctx, bits);
  }

  // FP formats are not determined by width alone: 16 bits is either IEEE
  // binary16 (half) or bfloat16. only BF16 instructions and values whose
  // IR type is bfloat ask for FPFormat::BFloat
  llvm::Type *getFPType(unsigned bits, FPFormat fmt = FPFormat::IEEE) {
    if (fmt == FPFormat::BFloat) {
      if (bits == 16)
        return llvm::Type::getBFloatTy(Ctx);
      llvm::report_fatal_error("getFPType(): bfloat is 16 bits wide, not " +
                               llvm::Twine(bits));
    }
    if (bits == 16)
      return llvm::Type::getHalfTy(Ctx);
    else if (bits == 32)
      return llvm::Type::getFloatTy(Ctx);
    else if (bits == 64)
      return llvm::Type::getDoubleTy(Ctx);
    else if (bits == 128)
      return llvm::Type::getFP128Ty(Ctx);
    // a lifter bug: checkTypeSupport() and the instruction lifters are
    // meant to reject anything else first
    llvm::report_fatal_error("getFPType(): no FP type is " + llvm::Twine(bits) +
                             " bits wide");
  }

  // Takes an LLVM Type*, constructs a mask value of this type with
  // mask value = W - 1 where W is the bitwidth of the element type if a vector
  // type or the bitwidth of the type if an integer
  llvm::Value *getMaskByType(llvm::Type *llvm_ty);

  [[noreturn]] void visitError() {
    out->flush();
    std::string str(InstPrinter->getOpcodeName(CurInst->getOpcode()));
    *out << "\nERROR: Unsupported instruction: " << str << "\n";
    out->flush();
    exit(-1);
  }

  // lifted instructions are named using the number of the assembly
  // instruction they come from
  std::string nextName() {
    std::stringstream ss;
    ss << "a" << asmInstNum << "_" << llvmInstNum++;
    return ss.str();
  }

  llvm::AllocaInst *createAlloca(llvm::Type *ty, llvm::Value *sz,
                                 const std::string &NameStr) {
    return new llvm::AllocaInst(ty, 0, sz, NameStr, LLVMBB);
  }

  llvm::GetElementPtrInst *createGEP(llvm::Type *ty, llvm::Value *v,
                                     llvm::ArrayRef<llvm::Value *> idxlist,
                                     const std::string &NameStr) {
    return llvm::GetElementPtrInst::Create(ty, v, idxlist, NameStr, LLVMBB);
  }

  void createBranch(llvm::Value *c, llvm::BasicBlock *t, llvm::BasicBlock *f) {
    llvm::CondBrInst::Create(c, t, f, LLVMBB);
  }

  void createBranch(llvm::BasicBlock *dst) {
    llvm::UncondBrInst::Create(dst, LLVMBB);
  }

  llvm::LoadInst *createLoad(llvm::Type *ty, llvm::Value *ptr) {
    return new llvm::LoadInst(ty, ptr, nextName(), false, llvm::Align(1),
                              LLVMBB);
  }

  void createStore(llvm::Value *v, llvm::Value *ptr) {
    new llvm::StoreInst(v, ptr, false, llvm::Align(1), LLVMBB);
  }

  llvm::Value *createTrap() {
    auto decl = llvm::Intrinsic::getOrInsertDeclaration(LiftedModule,
                                                        llvm::Intrinsic::trap);
    return llvm::CallInst::Create(decl, "", LLVMBB);
  }

  llvm::Value *createUnreachable() {
    return new llvm::UnreachableInst(Ctx, LLVMBB);
  }

  llvm::Value *createSMin(llvm::Value *a, llvm::Value *b) {
    auto decl = llvm::Intrinsic::getOrInsertDeclaration(
        LiftedModule, llvm::Intrinsic::smin, a->getType());
    return llvm::CallInst::Create(decl, {a, b}, nextName(), LLVMBB);
  }

  llvm::Value *createSMax(llvm::Value *a, llvm::Value *b) {
    auto decl = llvm::Intrinsic::getOrInsertDeclaration(
        LiftedModule, llvm::Intrinsic::smax, a->getType());
    return llvm::CallInst::Create(decl, {a, b}, nextName(), LLVMBB);
  }

  llvm::Value *createUMin(llvm::Value *a, llvm::Value *b) {
    auto decl = llvm::Intrinsic::getOrInsertDeclaration(
        LiftedModule, llvm::Intrinsic::umin, a->getType());
    return llvm::CallInst::Create(decl, {a, b}, nextName(), LLVMBB);
  }

  llvm::Value *createUMax(llvm::Value *a, llvm::Value *b) {
    auto decl = llvm::Intrinsic::getOrInsertDeclaration(
        LiftedModule, llvm::Intrinsic::umax, a->getType());
    return llvm::CallInst::Create(decl, {a, b}, nextName(), LLVMBB);
  }

  llvm::Value *createMinimumNum(llvm::Value *a, llvm::Value *b) {
    auto decl = llvm::Intrinsic::getOrInsertDeclaration(
        LiftedModule, llvm::Intrinsic::minimumnum, a->getType());
    return llvm::CallInst::Create(decl, {a, b}, nextName(), LLVMBB);
  }

  llvm::Value *createMaximumNum(llvm::Value *a, llvm::Value *b) {
    auto decl = llvm::Intrinsic::getOrInsertDeclaration(
        LiftedModule, llvm::Intrinsic::maximumnum, a->getType());
    return llvm::CallInst::Create(decl, {a, b}, nextName(), LLVMBB);
  }

  llvm::Value *createFNeg(llvm::Value *v) {
    return llvm::UnaryOperator::CreateFNeg(v, nextName(), LLVMBB);
  }

  llvm::Value *createFAbs(llvm::Value *v) {
    auto fabs_decl = llvm::Intrinsic::getOrInsertDeclaration(
        LiftedModule, llvm::Intrinsic::fabs, v->getType());
    return llvm::CallInst::Create(fabs_decl, {v}, nextName(), LLVMBB);
  }

  llvm::Value *createCopySign(llvm::Value *mag, llvm::Value *sign) {
    auto copysign_decl = llvm::Intrinsic::getOrInsertDeclaration(
        LiftedModule, llvm::Intrinsic::copysign, mag->getType());
    return llvm::CallInst::Create(copysign_decl, {mag, sign}, nextName(),
                                  LLVMBB);
  }

  llvm::CallInst *createSSubOverflow(llvm::Value *a, llvm::Value *b) {
    auto ssub_decl = llvm::Intrinsic::getOrInsertDeclaration(
        LiftedModule, llvm::Intrinsic::ssub_with_overflow, a->getType());
    return llvm::CallInst::Create(ssub_decl, {a, b}, nextName(), LLVMBB);
  }

  llvm::CallInst *createSAddOverflow(llvm::Value *a, llvm::Value *b) {
    auto sadd_decl = llvm::Intrinsic::getOrInsertDeclaration(
        LiftedModule, llvm::Intrinsic::sadd_with_overflow, a->getType());
    return llvm::CallInst::Create(sadd_decl, {a, b}, nextName(), LLVMBB);
  }

  llvm::CallInst *createUAddOverflow(llvm::Value *a, llvm::Value *b) {
    auto uadd_decl = llvm::Intrinsic::getOrInsertDeclaration(
        LiftedModule, llvm::Intrinsic::uadd_with_overflow, a->getType());
    return llvm::CallInst::Create(uadd_decl, {a, b}, nextName(), LLVMBB);
  }

  llvm::CallInst *createUAddSat(llvm::Value *a, llvm::Value *b) {
    auto uadd_decl = llvm::Intrinsic::getOrInsertDeclaration(
        LiftedModule, llvm::Intrinsic::uadd_sat, a->getType());
    return llvm::CallInst::Create(uadd_decl, {a, b}, nextName(), LLVMBB);
  }

  llvm::CallInst *createUSubSat(llvm::Value *a, llvm::Value *b) {
    auto usub_decl = llvm::Intrinsic::getOrInsertDeclaration(
        LiftedModule, llvm::Intrinsic::usub_sat, a->getType());
    return llvm::CallInst::Create(usub_decl, {a, b}, nextName(), LLVMBB);
  }

  llvm::CallInst *createSAddSat(llvm::Value *a, llvm::Value *b) {
    auto sadd_decl = llvm::Intrinsic::getOrInsertDeclaration(
        LiftedModule, llvm::Intrinsic::sadd_sat, a->getType());
    return llvm::CallInst::Create(sadd_decl, {a, b}, nextName(), LLVMBB);
  }

  llvm::CallInst *createSSubSat(llvm::Value *a, llvm::Value *b) {
    auto ssub_decl = llvm::Intrinsic::getOrInsertDeclaration(
        LiftedModule, llvm::Intrinsic::ssub_sat, a->getType());
    return llvm::CallInst::Create(ssub_decl, {a, b}, nextName(), LLVMBB);
  }

  llvm::CallInst *createCtPop(llvm::Value *v) {
    auto decl = llvm::Intrinsic::getOrInsertDeclaration(
        LiftedModule, llvm::Intrinsic::ctpop, v->getType());
    return llvm::CallInst::Create(decl, {v}, nextName(), LLVMBB);
  }

  llvm::CastInst *createPtrToInt(llvm::Value *v, llvm::Type *ty) {
    return new llvm::PtrToIntInst(v, ty, nextName(), LLVMBB);
  }

  llvm::InsertElementInst *createInsertElement(llvm::Value *vec,
                                               llvm::Value *val, int idx) {
    auto idxv = getUnsignedIntConst(idx, 32);
    return llvm::InsertElementInst::Create(vec, val, idxv, nextName(), LLVMBB);
  }

  llvm::InsertElementInst *
  createInsertElement(llvm::Value *vec, llvm::Value *val, llvm::Value *idx) {
    return llvm::InsertElementInst::Create(vec, val, idx, nextName(), LLVMBB);
  }

  llvm::ExtractElementInst *createExtractElement(llvm::Value *v,
                                                 llvm::Value *idx) {
    return llvm::ExtractElementInst::Create(v, idx, nextName(), LLVMBB);
  }

  llvm::ExtractElementInst *createExtractElement(llvm::Value *v, int idx) {
    auto idxv = getUnsignedIntConst(idx, 32);
    return llvm::ExtractElementInst::Create(v, idxv, nextName(), LLVMBB);
  }

  llvm::ShuffleVectorInst *createShuffleVector(llvm::Value *v,
                                               llvm::ArrayRef<int> mask) {
    return new llvm::ShuffleVectorInst(v, mask, nextName(), LLVMBB);
  }

  llvm::ShuffleVectorInst *createShuffleVector(llvm::Value *v,
                                               llvm::Value *mask) {
    return new llvm::ShuffleVectorInst(v, mask, nextName(), LLVMBB);
  }

  llvm::ShuffleVectorInst *createShuffleVector(llvm::Value *v, llvm::Value *x,
                                               llvm::ArrayRef<int> mask) {
    return new llvm::ShuffleVectorInst(v, x, mask, nextName(), LLVMBB);
  }

  llvm::ShuffleVectorInst *createShuffleVector(llvm::Value *v1, llvm::Value *v2,
                                               llvm::Value *mask) {
    return new llvm::ShuffleVectorInst(v1, v2, mask, nextName(), LLVMBB);
  }

  llvm::ExtractValueInst *createExtractValue(llvm::Value *v,
                                             llvm::ArrayRef<unsigned> idxs) {
    return llvm::ExtractValueInst::Create(v, idxs, nextName(), LLVMBB);
  }

  llvm::ReturnInst *createReturn(llvm::Value *v) {
    return llvm::ReturnInst::Create(Ctx, v, LLVMBB);
  }

  llvm::CallInst *createFShr(llvm::Value *a, llvm::Value *b, llvm::Value *c) {
    auto *decl = llvm::Intrinsic::getOrInsertDeclaration(
        LiftedModule, llvm::Intrinsic::fshr, a->getType());
    return llvm::CallInst::Create(decl, {a, b, c}, nextName(), LLVMBB);
  }

  llvm::CallInst *createFShl(llvm::Value *a, llvm::Value *b, llvm::Value *c) {
    auto *decl = llvm::Intrinsic::getOrInsertDeclaration(
        LiftedModule, llvm::Intrinsic::fshl, a->getType());
    return llvm::CallInst::Create(decl, {a, b, c}, nextName(), LLVMBB);
  }

  llvm::CallInst *createBitReverse(llvm::Value *v) {
    auto *decl = llvm::Intrinsic::getOrInsertDeclaration(
        LiftedModule, llvm::Intrinsic::bitreverse, v->getType());
    return llvm::CallInst::Create(decl, {v}, nextName(), LLVMBB);
  }

  llvm::CallInst *createClmul(llvm::Value *a, llvm::Value *b) {
    auto *decl = llvm::Intrinsic::getOrInsertDeclaration(
        LiftedModule, llvm::Intrinsic::clmul, a->getType());
    return llvm::CallInst::Create(decl, {a, b}, nextName(), LLVMBB);
  }

  llvm::CallInst *createAbs(llvm::Value *v) {
    auto *decl = llvm::Intrinsic::getOrInsertDeclaration(
        LiftedModule, llvm::Intrinsic::abs, v->getType());
    return llvm::CallInst::Create(decl, {v, getBoolConst(false)}, nextName(),
                                  LLVMBB);
  }

  llvm::CallInst *createCtlz(llvm::Value *v) {
    auto *decl = llvm::Intrinsic::getOrInsertDeclaration(
        LiftedModule, llvm::Intrinsic::ctlz, v->getType());
    return llvm::CallInst::Create(decl, {v, getBoolConst(false)}, nextName(),
                                  LLVMBB);
  }

  // count leading sign bits, not including the sign bit itself: bit i of
  // (v ^ (v >>s 1)) is v[i] ^ v[i+1] and its top bit is always zero, so
  // its leading zero count is one more than the leading sign bit count
  llvm::Value *createCls(llvm::Value *v) {
    auto *one = llvm::ConstantInt::get(v->getType(), 1);
    auto *x = createXor(v, createRawAShr(v, one));
    return createSub(createCtlz(x), one);
  }

  llvm::CallInst *createCttz(llvm::Value *v) {
    auto *decl = llvm::Intrinsic::getOrInsertDeclaration(
        LiftedModule, llvm::Intrinsic::cttz, v->getType());
    return llvm::CallInst::Create(decl, {v, getBoolConst(false)}, nextName(),
                                  LLVMBB);
  }

  llvm::CallInst *createBSwap(llvm::Value *v) {
    auto *decl = llvm::Intrinsic::getOrInsertDeclaration(
        LiftedModule, llvm::Intrinsic::bswap, v->getType());
    return llvm::CallInst::Create(decl, {v}, nextName(), LLVMBB);
  }

  llvm::CallInst *createVectorReduceAdd(llvm::Value *v) {
    auto *decl = llvm::Intrinsic::getOrInsertDeclaration(
        LiftedModule, llvm::Intrinsic::vector_reduce_add, v->getType());
    return llvm::CallInst::Create(decl, {v}, nextName(), LLVMBB);
  }

  llvm::CallInst *createFusedMultiplyAdd(llvm::Value *a, llvm::Value *b,
                                         llvm::Value *c) {
    auto *decl = llvm::Intrinsic::getOrInsertDeclaration(
        LiftedModule, llvm::Intrinsic::fma, a->getType());
    return llvm::CallInst::Create(decl, {a, b, c}, nextName(), LLVMBB);
  }

  llvm::CallInst *createIsFPClass(llvm::Value *a, uint32_t test) {
    auto *decl = llvm::Intrinsic::getOrInsertDeclaration(
        LiftedModule, llvm::Intrinsic::is_fpclass, a->getType());
    return llvm::CallInst::Create(
        decl, {a, llvm::ConstantInt::get(Ctx, llvm::APInt(32, test))},
        nextName(), LLVMBB);
  }

  llvm::CallInst *createSQRT(llvm::Value *v) {
    auto *decl = llvm::Intrinsic::getOrInsertDeclaration(
        LiftedModule, llvm::Intrinsic::sqrt, v->getType());
    return llvm::CallInst::Create(decl, {v}, nextName(), LLVMBB);
  }

  llvm::CallInst *createRound(llvm::Value *v) {
    auto *decl = llvm::Intrinsic::getOrInsertDeclaration(
        LiftedModule, llvm::Intrinsic::rint, v->getType());
    return llvm::CallInst::Create(decl, {v}, nextName(), LLVMBB);
  }

  llvm::CallInst *createConstrainedRound(llvm::Value *v, llvm::Metadata *md) {
    auto *decl = llvm::Intrinsic::getOrInsertDeclaration(
        LiftedModule, llvm::Intrinsic::experimental_constrained_round,
        v->getType());
    return llvm::CallInst::Create(
        decl, {v, llvm::MetadataAsValue::get(Ctx, md)}, nextName(), LLVMBB);
  }

  llvm::CallInst *createConstrainedFloor(llvm::Value *v, llvm::Metadata *md) {
    auto *decl = llvm::Intrinsic::getOrInsertDeclaration(
        LiftedModule, llvm::Intrinsic::experimental_constrained_floor,
        v->getType());
    return llvm::CallInst::Create(
        decl, {v, llvm::MetadataAsValue::get(Ctx, md)}, nextName(), LLVMBB);
  }

  llvm::CallInst *createConstrainedCeil(llvm::Value *v, llvm::Metadata *md) {
    auto *decl = llvm::Intrinsic::getOrInsertDeclaration(
        LiftedModule, llvm::Intrinsic::experimental_constrained_ceil,
        v->getType());
    return llvm::CallInst::Create(
        decl, {v, llvm::MetadataAsValue::get(Ctx, md)}, nextName(), LLVMBB);
  }

  llvm::CallInst *createConstrainedRound(llvm::Value *v) {
    return createConstrainedRound(v,
                                  llvm::MDString::get(Ctx, "fpexcept.strict"));
  }

  llvm::CallInst *createConstrainedFloor(llvm::Value *v) {
    return createConstrainedFloor(v,
                                  llvm::MDString::get(Ctx, "fpexcept.strict"));
  }

  llvm::CallInst *createConstrainedCeil(llvm::Value *v) {
    return createConstrainedCeil(v,
                                 llvm::MDString::get(Ctx, "fpexcept.strict"));
  }

  llvm::SelectInst *createSelect(llvm::Value *cond, llvm::Value *a,
                                 llvm::Value *b) {
    return llvm::SelectInst::Create(cond, a, b, nextName(), LLVMBB);
  }

  llvm::ICmpInst *createICmp(llvm::ICmpInst::Predicate p, llvm::Value *a,
                             llvm::Value *b) {
    return new llvm::ICmpInst(LLVMBB, p, a, b, nextName());
  }

  llvm::FCmpInst *createFCmp(llvm::FCmpInst::Predicate p, llvm::Value *a,
                             llvm::Value *b) {
    return new llvm::FCmpInst(LLVMBB, p, a, b, nextName());
  }

  llvm::BinaryOperator *createBinop(llvm::Value *a, llvm::Value *b,
                                    llvm::Instruction::BinaryOps op) {
    return llvm::BinaryOperator::Create(op, a, b, nextName(), LLVMBB);
  }

  llvm::BinaryOperator *createUDiv(llvm::Value *a, llvm::Value *b) {
    return llvm::BinaryOperator::Create(llvm::Instruction::UDiv, a, b,
                                        nextName(), LLVMBB);
  }

  llvm::BinaryOperator *createSDiv(llvm::Value *a, llvm::Value *b) {
    return llvm::BinaryOperator::Create(llvm::Instruction::SDiv, a, b,
                                        nextName(), LLVMBB);
  }

  llvm::BinaryOperator *createFDiv(llvm::Value *a, llvm::Value *b) {
    return llvm::BinaryOperator::Create(llvm::Instruction::FDiv, a, b,
                                        nextName(), LLVMBB);
  }

  llvm::BinaryOperator *createURem(llvm::Value *a, llvm::Value *b) {
    return llvm::BinaryOperator::Create(llvm::Instruction::URem, a, b,
                                        nextName(), LLVMBB);
  }

  llvm::BinaryOperator *createSRem(llvm::Value *a, llvm::Value *b) {
    return llvm::BinaryOperator::Create(llvm::Instruction::SRem, a, b,
                                        nextName(), LLVMBB);
  }

  llvm::BinaryOperator *createMul(llvm::Value *a, llvm::Value *b) {
    return llvm::BinaryOperator::Create(llvm::Instruction::Mul, a, b,
                                        nextName(), LLVMBB);
  }

  llvm::BinaryOperator *createAdd(llvm::Value *a, llvm::Value *b) {
    return llvm::BinaryOperator::Create(llvm::Instruction::Add, a, b,
                                        nextName(), LLVMBB);
  }

  llvm::BinaryOperator *createFAdd(llvm::Value *a, llvm::Value *b) {
    return llvm::BinaryOperator::Create(llvm::Instruction::FAdd, a, b,
                                        nextName(), LLVMBB);
  }

  llvm::BinaryOperator *createSub(llvm::Value *a, llvm::Value *b) {
    return llvm::BinaryOperator::Create(llvm::Instruction::Sub, a, b,
                                        nextName(), LLVMBB);
  }

  llvm::BinaryOperator *createFSub(llvm::Value *a, llvm::Value *b) {
    return llvm::BinaryOperator::Create(llvm::Instruction::FSub, a, b,
                                        nextName(), LLVMBB);
  }

  llvm::BinaryOperator *createFMul(llvm::Value *a, llvm::Value *b) {
    return llvm::BinaryOperator::Create(llvm::Instruction::FMul, a, b,
                                        nextName(), LLVMBB);
  }

  llvm::Value *createRawLShr(llvm::Value *a, llvm::Value *b) {
    return llvm::BinaryOperator::Create(llvm::Instruction::LShr, a, b,
                                        nextName(), LLVMBB);
  }

  llvm::Value *createMaskedLShr(llvm::Value *a, llvm::Value *b) {
    assert(a->getType() == b->getType() && "Expected values of same type");

    // Get an LLVM mask for b to get shift value less than bit width of a
    // In LLVM shift >= bitwidth -> poison
    auto mask = getMaskByType(a->getType());
    assert(a->getType() == mask->getType() && "Expected values of same type");

    auto masked = llvm::BinaryOperator::Create(llvm::Instruction::And, mask, b,
                                               nextName(), LLVMBB);
    return llvm::BinaryOperator::Create(llvm::Instruction::LShr, a, masked,
                                        nextName(), LLVMBB);
  }

  llvm::Value *createRawAShr(llvm::Value *a, llvm::Value *b) {
    return llvm::BinaryOperator::Create(llvm::Instruction::AShr, a, b,
                                        nextName(), LLVMBB);
  }

  llvm::Value *createMaskedAShr(llvm::Value *a, llvm::Value *b) {
    assert(a->getType() == b->getType() && "Expected values of same type");

    // Get an LLVM mask for b to get shift value less than bit width of a
    // In LLVM shift >= bitwidth -> poison
    auto mask = getMaskByType(a->getType());
    assert(a->getType() == mask->getType() && "Expected values of same type");

    auto masked = llvm::BinaryOperator::Create(llvm::Instruction::And, mask, b,
                                               nextName(), LLVMBB);
    return llvm::BinaryOperator::Create(llvm::Instruction::AShr, a, masked,
                                        nextName(), LLVMBB);
  }

  llvm::Value *createRawShl(llvm::Value *a, llvm::Value *b) {
    return llvm::BinaryOperator::Create(llvm::Instruction::Shl, a, b,
                                        nextName(), LLVMBB);
  }

  llvm::Value *createMaskedShl(llvm::Value *a, llvm::Value *b) {
    assert(a->getType() == b->getType() && "Expected values of same type");

    // Get an LLVM mask for b to get shift value less than bit width of a
    // In LLVM shift >= bitwidth -> poison
    auto mask = getMaskByType(a->getType());
    assert(a->getType() == mask->getType() && "Expected values of same type");

    auto masked = llvm::BinaryOperator::Create(llvm::Instruction::And, mask, b,
                                               nextName(), LLVMBB);
    return llvm::BinaryOperator::Create(llvm::Instruction::Shl, a, masked,
                                        nextName(), LLVMBB);
  }

  /*
   * an integer wider than one register travels in ceil(N / limbBits)
   * register-sized limbs, least significant first. these two convert
   * between that representation and a single value.
   *
   * the value handed to splitIntoLimbs must already be a whole number of
   * limbs wide -- enforceSExtZExt widens it and fills the high bits of
   * the top limb with unknown values, since the ABI leaves them
   * unspecified. concatLimbs likewise returns a whole number of limbs,
   * for checkIntegerABI to narrow back down to the source type.
   */
  std::vector<llvm::Value *> splitIntoLimbs(llvm::Value *V, unsigned limbBits) {
    auto W = getBitWidth(V);
    assert(W % limbBits == 0 && "value is not a whole number of limbs");
    auto *limbTy = getIntTy(limbBits);
    std::vector<llvm::Value *> limbs;
    for (unsigned i = 0, n = W / limbBits; i != n; ++i) {
      auto *shifted =
          i == 0 ? V : createRawLShr(V, getUnsignedIntConst(i * limbBits, W));
      limbs.push_back(W == limbBits ? shifted : createTrunc(shifted, limbTy));
    }
    return limbs;
  }

  llvm::Value *concatLimbs(const std::vector<llvm::Value *> &limbs) {
    assert(!limbs.empty());
    auto limbBits = getBitWidth(limbs[0]);
    auto W = limbBits * limbs.size();
    if (limbs.size() == 1)
      return limbs[0];
    auto *wideTy = getIntTy(W);
    llvm::Value *acc = createZExt(limbs[0], wideTy);
    for (unsigned i = 1; i != limbs.size(); ++i) {
      assert(getBitWidth(limbs[i]) == limbBits && "ragged limbs");
      auto *ext = createZExt(limbs[i], wideTy);
      auto *shifted = createRawShl(ext, getUnsignedIntConst(i * limbBits, W));
      acc = createOr(acc, shifted);
    }
    return acc;
  }

  llvm::Value *getLowOnes(int ones, int w) {
    auto zero = getUnsignedIntConst(0, ones);
    auto one = getUnsignedIntConst(1, ones);
    auto minusOne = createSub(zero, one);
    return createZExt(minusOne, getIntTy(w));
  }

  llvm::Value *createMSL(llvm::Value *a, int b) {
    auto v = llvm::BinaryOperator::Create(
        llvm::Instruction::Shl, a, getUnsignedIntConst(b, getBitWidth(a)),
        nextName(), LLVMBB);
    auto ones = getLowOnes(b, getBitWidth(a));
    return createOr(v, ones);
  }

  llvm::BinaryOperator *createAnd(llvm::Value *a, llvm::Value *b) {
    return llvm::BinaryOperator::Create(llvm::Instruction::And, a, b,
                                        nextName(), LLVMBB);
  }

  llvm::BinaryOperator *createOr(llvm::Value *a, llvm::Value *b) {
    return llvm::BinaryOperator::Create(llvm::Instruction::Or, a, b, nextName(),
                                        LLVMBB);
  }

  llvm::BinaryOperator *createXor(llvm::Value *a, llvm::Value *b) {
    return llvm::BinaryOperator::Create(llvm::Instruction::Xor, a, b,
                                        nextName(), LLVMBB);
  }

  llvm::BinaryOperator *createNot(llvm::Value *a) {
    auto NegOne = getAllOnesConst(a->getType());
    return llvm::BinaryOperator::Create(llvm::Instruction::Xor, a, NegOne,
                                        nextName(), LLVMBB);
  }

  llvm::CallInst *createUnknownInt(unsigned Width);
  llvm::CallInst *createSharedInt(const std::string &key, unsigned width);

  llvm::Value *createTrunc(llvm::Value *v, llvm::Type *t) {
    if (v->getType() == t)
      return v;
    return llvm::CastInst::Create(llvm::Instruction::Trunc, v, t, nextName(),
                                  LLVMBB);
  }

  llvm::CastInst *createSExt(llvm::Value *v, llvm::Type *t) {
    return llvm::CastInst::Create(llvm::Instruction::SExt, v, t, nextName(),
                                  LLVMBB);
  }

  llvm::CastInst *createZExt(llvm::Value *v, llvm::Type *t) {
    return llvm::CastInst::Create(llvm::Instruction::ZExt, v, t, nextName(),
                                  LLVMBB);
  }

  llvm::CallInst *createFPToUI_sat(llvm::Value *v, llvm::Type *t) {
    auto decl = llvm::Intrinsic::getOrInsertDeclaration(
        LiftedModule, llvm::Intrinsic::fptoui_sat, {t, v->getType()});
    return llvm::CallInst::Create(decl, {v}, nextName(), LLVMBB);
  }

  llvm::CallInst *createFPToSI_sat(llvm::Value *v, llvm::Type *t) {
    auto decl = llvm::Intrinsic::getOrInsertDeclaration(
        LiftedModule, llvm::Intrinsic::fptosi_sat, {t, v->getType()});
    return llvm::CallInst::Create(decl, {v}, nextName(), LLVMBB);
  }

  llvm::CastInst *createUIToFP(llvm::Value *v, llvm::Type *t) {
    return llvm::CastInst::Create(llvm::Instruction::UIToFP, v, t, nextName(),
                                  LLVMBB);
  }

  llvm::CastInst *createSIToFP(llvm::Value *v, llvm::Type *t) {
    return llvm::CastInst::Create(llvm::Instruction::SIToFP, v, t, nextName(),
                                  LLVMBB);
  }

  llvm::CastInst *createFPTrunc(llvm::Value *v, llvm::Type *t) {
    return llvm::CastInst::Create(llvm::Instruction::FPTrunc, v, t, nextName(),
                                  LLVMBB);
  }

  llvm::CastInst *createFPExt(llvm::Value *v, llvm::Type *t) {
    return llvm::CastInst::Create(llvm::Instruction::FPExt, v, t, nextName(),
                                  LLVMBB);
  }

  llvm::CastInst *createBitCast(llvm::Value *v, llvm::Type *t) {
    return llvm::CastInst::Create(llvm::Instruction::BitCast, v, t, nextName(),
                                  LLVMBB);
  }

  llvm::CastInst *createCast(llvm::Value *v, llvm::Type *t,
                             llvm::Instruction::CastOps op) {
    return llvm::CastInst::Create(op, v, t, nextName(), LLVMBB);
  }

  llvm::Value *splat(llvm::Value *v, unsigned numElts, unsigned eltSize) {
    assert(getBitWidth(v) == eltSize);
    llvm::Value *res = getUndefVec(numElts, eltSize);
    for (unsigned i = 0; i < numElts; ++i)
      res = createInsertElement(res, v, i);
    return res;
  }

  enum class extKind { SExt, ZExt, None };

  llvm::Value *addPairs(llvm::Value *src, unsigned eltSize, unsigned numElts,
                        extKind ext) {
    auto bigEltTy = getIntTy(2 * eltSize);
    llvm::Value *res = getUndefVec(numElts / 2, 2 * eltSize);
    for (unsigned i = 0; i < numElts; i += 2) {
      auto elt1 = createExtractElement(src, i);
      auto elt2 = createExtractElement(src, i + 1);
      auto ext1 = ext == extKind::SExt ? createSExt(elt1, bigEltTy)
                                       : createZExt(elt1, bigEltTy);
      auto ext2 = ext == extKind::SExt ? createSExt(elt2, bigEltTy)
                                       : createZExt(elt2, bigEltTy);
      auto sum = createAdd(ext1, ext2);
      res = createInsertElement(res, sum, i / 2);
    }
    return res;
  }

  unsigned getBitWidth(llvm::Type *ty) {
    if (auto vTy = dyn_cast<llvm::VectorType>(ty)) {
      return vTy->getScalarSizeInBits() *
             vTy->getElementCount().getFixedValue();
    } else if (ty->isIntegerTy()) {
      return ty->getIntegerBitWidth();
    } else if (ty->isHalfTy() || ty->isBFloatTy()) {
      return 16;
    } else if (ty->isFloatTy()) {
      return 32;
    } else if (ty->isDoubleTy()) {
      return 64;
    } else if (ty->isFP128Ty()) {
      return 128;
    } else if (ty->isPointerTy()) {
      return 64;
    }
    // a lifter bug: checkSupport() is meant to reject anything else first
    std::string str;
    llvm::raw_string_ostream os(str);
    ty->print(os);
    llvm::report_fatal_error("getBitWidth(): unsupported type " +
                             llvm::Twine(str));
  }

  unsigned getBitWidth(llvm::Value *V) {
    return getBitWidth(V->getType());
  }

  // a symbol operand of an instruction: a symbol plus a constant offset,
  // under a relocation specifier such as AArch64's :lo12: or RISC-V's %lo
  // (NO_SPECIFIER if there is none)
  struct SymbolOperand {
    std::string name;
    int64_t offset{0};
    uint16_t specifier{0};
  };
  // decode sym, sym + c, or sym - c, optionally wrapped in a specifier;
  // exit with an error for any other expression
  SymbolOperand decodeSymbolOperand(const llvm::MCExpr *expr);
  std::string demangle(const std::string &name);
  // the address that a symbol operand refers to -- its lifted global plus
  // its offset -- and the operand's specifier
  std::pair<llvm::Value *, uint16_t> getExprVar(const llvm::MCExpr *expr);

  // the value that a register holding the high part of a symbol's address
  // (RISC-V %hi, AArch64 ADRP) must have: an arbitrary 64-bit value, one per
  // key, made once in the entry block so it is the same along every path
  std::map<std::string, llvm::Value *> hiTags;
  llvm::Value *getHiTag(const std::string &key);
  // The signed low byte controls direction; oversized shifts produce zero.
  llvm::Value *createUSHL(llvm::Value *a, llvm::Value *b);
  // The signed low byte controls direction; oversized right shifts sign-fill.
  llvm::Value *createSSHL(llvm::Value *a, llvm::Value *b);
  llvm::Value *rev(llvm::Value *in, unsigned eltSize, unsigned amt);
  llvm::Value *dupElts(llvm::Value *v, unsigned numElts, unsigned eltSize);
  llvm::Value *concat(llvm::Value *a, llvm::Value *b);
  // div by 0 and INT_MIN / -1 is UB for LLVM. This checks for these conditions
  // and substitutes the specified value.
  llvm::Value *createCheckedUDiv(llvm::Value *a, llvm::Value *b,
                                 llvm::Value *ifDivByZero);
  llvm::Value *createCheckedSDiv(llvm::Value *a, llvm::Value *b,
                                 llvm::Value *ifDivByZero,
                                 llvm::Value *ifOverflow);
  llvm::Value *createCheckedURem(llvm::Value *a, llvm::Value *b,
                                 llvm::Value *ifDivByZero);
  llvm::Value *createCheckedSRem(llvm::Value *a, llvm::Value *b,
                                 llvm::Value *ifDivByZero,
                                 llvm::Value *ifOverflow);
  void assertSame(llvm::Value *a, llvm::Value *b);
  llvm::Value *guardIntegerABI(llvm::Value *value, llvm::Value *valid);
  // the callee is the symbol in operand opNum of the current instruction
  void doDirectCall(unsigned opNum = 0);
  llvm::Instruction *getCurLLVMInst();
  // the source call whose call-site facts (signature, calling convention,
  // attributes) the current assembly call takes. callee is the function or
  // other global the assembly calls, or null for an indirect call. exits
  // with an error if no source call can be identified
  llvm::CallInst *findSourceCall(llvm::Value *callee);
  // the type that a direct call to callee is lifted with, when it came from
  // the source call CI
  static llvm::FunctionType *directCallType(const llvm::CallInst &CI,
                                            const llvm::Value *callee);
  // the intrinsic that a symbol the assembly calls stands for, if any
  llvm::Intrinsic::ID intrinsicFor(llvm::StringRef name) const;
  // the backend merges llvm.sin and llvm.cos of the same value into a call
  // to sincos (double) or sincosf (float), which src doesn't declare. for
  // such a name, the FP type it works on; otherwise null
  llvm::Type *synthesizedSinCosType(llvm::StringRef name) const;
  // narrowing FP conversion with round to odd; NaN results unspecified
  llvm::Value *createRoundOddTrunc(llvm::Value *op, llvm::Type *dstTy);
  // give a synthesized, always-inlined helper srcFn's target attributes
  void copyTargetAttrs(llvm::Function *fn) const;
  llvm::Function *createSinCos(const std::string &name, llvm::Type *ty);
  // the backend lowers fptrunc to bfloat, where no instruction does it, to
  // a call to __truncsfbf2 (float) or __truncdfbf2 (double), which src
  // doesn't declare. for such a name, the FP type it converts from;
  // otherwise null
  llvm::Type *synthesizedBFloatTruncType(llvm::StringRef name) const;
  llvm::Function *createBFloatTrunc(const std::string &name, llvm::Type *ty);
  void splitSinCos(llvm::Function *fn);
  void liftInst(llvm::MCInst &I);
  void invalidateReg(unsigned Reg, unsigned Width);
  void createRegStorage(unsigned Reg, unsigned Width, const std::string &Name);
  // the pieces of run() that lifting an inline asm block reuses
  void parseAssembly();
  std::vector<std::pair<llvm::BasicBlock *, MCBasicBlock *>> createBlocks();
  void createUnmatchableCall();
  std::set<const MCBasicBlock *> findReachableBlocks();
  void liftBlock(llvm::BasicBlock *llvm_bb, MCBasicBlock *mc_bb,
                 std::set<llvm::BasicBlock *> &fallthroughBlocks);
  void createStackMem();
  std::pair<llvm::Function *, llvm::Function *> run();
  void avoidArgMD(llvm::CallInst *ci, const std::string &str);
  void checkInstSupport(llvm::Instruction &i, std::set<llvm::Type *> &typeSet);
  void checkSupport(llvm::Function *srcFn);
  virtual void fixupOptimizedTgt(llvm::Function *tgt);

  // a call doesn't preserve the stack below SP, or the argBytes bytes at SP
  // that hold its stack arguments. doCall() marks each call, right after it,
  // and clobberStackAtCalls() overwrites that memory, before optimization
  llvm::Function *callStackMarker{nullptr};
  std::vector<std::pair<llvm::CallInst *, uint64_t>> callStackMarkers;
  void markCallStack(uint64_t argBytes);
  void clobberStackAtCalls();
  // keep the optimizer from hiding memory accesses that can fault
  void protectMemoryAccesses();
  // set by marshallArgs(): the size of the call's stack argument area
  uint64_t callStackArgBytes{0};

  // How many bytes below its entry SP the function's stack frame
  // reaches, according to the CFA directives, or nullopt when that can't
  // be determined statically: no CFI, a CFA based on the frame pointer
  // (the frame below it is then not described, e.g. dynamic allocas,
  // realignment, or RVV spill space), or a directive we don't decode.
  std::optional<uint64_t> frameDepthFromCFI();

  // DWARF CFA expressions are target specific. Returns the base
  // register's DWARF number and the constant offset from it, or nullopt
  // if the expression isn't recognized.
  virtual std::optional<std::pair<int64_t, int64_t>>
  decodeCFAExpression(llvm::StringRef expr) {
    return std::nullopt;
  }

  virtual llvm::MCRegister stackPointerReg() = 0;
  virtual llvm::MCRegister framePointerReg() = 0;

  void assertTrue(llvm::Value *cond);
  void storeToMemoryValOffset(llvm::Value *base, llvm::Value *offset,
                              uint64_t size, llvm::Value *val);

  /********************************************************************
   * per-backend functionality goes here
   *******************************************************************/

  /*
   * setup the platform-specific execution environment: registers,
   * stack frame, flags, etc.
   */
  virtual void platformInit() = 0;
  /*
   * called once per function argument; exit with an error message if
   * this argument type is not supported by this lifter. this is where a
   * backend states ABI rules the calling convention model doesn't cover
   */
  virtual void checkArgSupport(llvm::Argument &arg) = 0;
  /*
   * the same, for the return type of the function being lifted
   */
  virtual void checkRetSupport(llvm::Type *ty) {}
  /*
   * the same, for the type of each parameter of a direct callee
   */
  virtual void checkCalleeArgSupport(llvm::Type *ty) {}
  /*
   * called once per Value type used in this function; exit with an
   * error message if we can't left operations on this type
   */
  virtual void checkTypeSupport(llvm::Type *ty) = 0;
  /*
   * lift a single instruction
   */
  virtual void lift(llvm::MCInst &I) = 0;
  /*
   * lift a function call
   */
  virtual void doCall(llvm::FunctionCallee FC, llvm::CallInst *llvmCI,
                      const std::string &calleeName) = 0;
  /*
   * lift a function return
   */
  virtual void doReturn() = 0;
  /*
   * source-side inline asm (mc2llvm_inline_asm.cpp). each inline asm call
   * in the source is expanded into assembly text using registers of our
   * choosing, lifted by a separate lifter instance into a helper function
   * with the asm's own type, and inlined back into the source. the
   * ISA-neutral parts live here; the hooks below supply the rest
   */

  // a register, as a register class (defined by each backend; class 0
  // must be the general purpose registers, which memory operands use as
  // their base) and an index within the class
  using AsmReg = std::pair<unsigned, unsigned>;

  struct AsmOperand {
    // Reg is a group of nregs registers, starting at reg, in class rc.
    // Mem is a memory operand, addressed by GPR reg. Sym is the address of
    // the global named sym. CondCode is an output that holds whether
    // condition cond (an ISA-defined code) holds. Label is asm goto's
    // label number `label`
    enum Kind { Reg, Mem, Imm, Sym, CondCode, Label } kind{Reg};
    std::string sym;
    unsigned label{0};
    // the constraint code we chose for the operand
    std::string code;
    unsigned rc{0};
    unsigned reg{~0U};
    unsigned nregs{1};
    // a register we pick must lie in [regLo, regHi]
    unsigned regLo{0}, regHi{~0U};
    int64_t imm{0};
    unsigned cond{0};
    llvm::Type *ty{nullptr};
    bool isOutput{false};
    // the call argument holding an input's value, or an indirect output's
    // address
    int argIdx{-1};
    // a direct output's position in the asm's result
    int retIdx{-1};
  };

  struct AsmPlan {
    // the expanded assembly, ready to parse
    std::string text;
    // template operands, in order
    std::vector<AsmOperand> ops;
    // the asm's own result type
    llvm::Type *asmRetTy{nullptr};
    // asm goto's labels. the helper then has an exit for each, after the
    // fallthrough exit, and returns the exit it took -- 0 for the
    // fallthrough, k + 1 for label k -- along with the asm's result
    unsigned numLabels{0};
    // registers the asm is allowed to modify: its register outputs and its
    // clobbers. every other register that asmPreservedRegs() lists must
    // have its original value when the asm finishes
    std::set<AsmReg> writable;
  };

  // a register whose value the asm must preserve unless it's writable:
  // `width` bits loaded from `storage`
  struct AsmCheckedReg {
    AsmReg reg;
    llvm::Value *storage;
    unsigned width;
    llvm::Value *entry{nullptr};
  };

  // in inline asm mode, the registers checked at the end of the asm, with
  // their values as it begins
  std::vector<AsmCheckedReg> asmChecked;

  // replace every inline asm call in fn with lifted code
  void rewriteInlineAsm(llvm::Function *fn);
  AsmPlan planInlineAsm(llvm::CallBase &CI);
  llvm::Function *liftInlineAsm(const AsmPlan &plan, llvm::FunctionType *fTy);
  void sizeInlineAsmStack();
  void finishInlineAsm(const AsmPlan &plan, unsigned exit);
  llvm::Function *moveHelperToModule(llvm::Function *helper,
                                     llvm::Module *dest);
  [[noreturn]] void asmError(const std::string &msg);
  void rejectNumericPCRelOperands();

  /*
   * hooks for lifting inline asm found in the source function
   */
  // a fresh lifter for this ISA, to lift the text of one asm block
  virtual std::unique_ptr<mc2llvm> createInlineAsmLifter(
      llvm::Function *fn, std::unique_ptr<llvm::MemoryBuffer> MB,
      std::unordered_map<unsigned, llvm::Instruction *> &lm) = 0;
  // a register name, as constraints and asm text spell it
  virtual std::optional<AsmReg> parseAsmRegName(llvm::StringRef name) = 0;
  // exit unless an operand (or, if isClobber, a clobber) may name r. for
  // a clobber, return whether the asm may then modify r; a clobber of a
  // register that llc reserves, and so ignores, leaves it checked
  virtual bool vetAsmFixedReg(AsmReg r, bool isClobber) = 0;
  // a clobber that isn't a register, and that we don't need to model
  virtual bool isIgnoredAsmClobber(llvm::StringRef name) = 0;
  // the registers of class rc that we may hand out, in the order we
  // prefer them
  virtual std::vector<unsigned> asmRegPool(unsigned rc) = 0;
  // understand constraint code `code`, other than the generic ones
  // ({reg}, a digit, m, i, n), filling in op's kind and, for a register,
  // its class and range; or return false
  virtual bool classifyAsmConstraint(llvm::StringRef code, AsmOperand &op) = 0;
  // the immediate after constraint-specific extension, or no value if v
  // doesn't fit. Both supported targets use ZeroOrOneBooleanContent;
  // generic immediates other than i1 use sign extension.
  virtual std::optional<int64_t> asmImmediate(llvm::StringRef code,
                                              llvm::ConstantInt *v) {
    return v->getBitWidth() == 1 ? v->getZExtValue() : v->getSExtValue();
  }
  // how many registers of class rc a value of type ty occupies, or 0 if
  // it can't go in that class
  virtual unsigned asmGroupSize(unsigned rc, llvm::Type *ty) = 0;
  // how operand op is printed with modifier mod (0 for none), following
  // the backend's AsmPrinter
  virtual std::string printAsmOperand(const AsmOperand &op, char mod) = 0;
  // create the architectural state, with unknown values, except for
  // registers that are always the same, such as a zero register
  virtual void createAsmMachineState() = 0;
  // place an input register operand's value, or a memory operand's
  // address
  virtual void writeAsmInput(const AsmOperand &op, llvm::Value *v) = 0;
  // the registers that asm must preserve unless it declares them
  virtual std::vector<AsmCheckedReg> asmPreservedRegs() = 0;
  // the value of a direct output, as the asm leaves it
  virtual llvm::Value *readAsmOutput(const AsmOperand &op) = 0;
  /*
   * which calling convention CCAssigner should model for this backend
   */
  virtual CCAssigner::Target ccTarget() const = 0;
  // whether vectors of bfloat are legal RVV types (Zvfbfmin); see
  // CCAssigner
  virtual bool ccRVVBF16() const {
    return false;
  }
  CCAssigner newCC(llvm::Type *retTy) const {
    return CCAssigner(ccTarget(), DL, retTy, ccRVVBF16());
  }
  /*
   * return an unconditional direct branch opcode, it should take a
   * single argument: the target BB
   */
  virtual unsigned branchInst() = 0;
  /*
   * exit unless this calling convention is supported: that of the
   * function being lifted, of a direct callee, or of an indirect call site
   */
  virtual void checkCallingConv(llvm::CallingConv::ID cc) = 0;
  /*
   * exit if the function being lifted, or its module, asks for codegen
   * this lifter doesn't model: a non-standard prologue or epilogue, a
   * shadow stack, landing pads, and the like. unlike checkCallingConv(),
   * this isn't applied to callees
   */
  virtual void checkCodegenSupport(llvm::Function *fn) {}
  /*
   * write a value back to the destination register of the instruction
   * currently being lifted, sign-extending to the register width if
   * asked to
   */
  virtual void updateOutputReg(llvm::Value *V, bool SExt = false) = 0;
};

} // end namespace lifter
