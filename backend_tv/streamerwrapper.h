#pragma once

#include "llvm/IR/BasicBlock.h"
#include "llvm/IR/Function.h"
#include "llvm/IR/Module.h"
#include "llvm/IR/Verifier.h"
#include "llvm/MC/MCAsmInfo.h"
#include "llvm/MC/MCContext.h"
#include "llvm/MC/MCInstPrinter.h"
#include "llvm/MC/MCParser/MCTargetAsmParser.h"
#include "llvm/MC/MCStreamer.h"
#include "llvm/MC/MCSymbol.h"
#include "llvm/MC/MCTargetOptions.h"
#include "llvm/MC/MCTargetOptionsCommandFlags.h"
#include "llvm/Passes/PassBuilder.h"
#include "llvm/Support/TargetSelect.h"
#include "llvm/Target/TargetMachine.h"

namespace lifter {
class MCStreamerWrapper;
}

#include "backend_tv/lifter.h"
#include "backend_tv/mc2llvm.h"

namespace lifter {

// Represents a basic block of machine instructions
class MCBasicBlock {
private:
  std::string name;
  std::vector<llvm::MCInst> Instrs;
  llvm::SetVector<MCBasicBlock *> Succs;

public:
  MCBasicBlock(const std::string &name) : name(name) {}

  const std::string &getName() const {
    return name;
  }

  auto &getInstrs() {
    return Instrs;
  }

  bool empty() const {
    return Instrs.size() == 0;
  }

  auto &getSuccs() {
    return Succs;
  }

  void addInst(llvm::MCInst &inst) {
    Instrs.push_back(inst);
  }

  void addInstBegin(llvm::MCInst &&inst) {
    Instrs.insert(Instrs.begin(), std::move(inst));
  }

  void addSucc(MCBasicBlock *succ_block) {
    Succs.insert(succ_block);
  }
};

struct OffsetSym {
  std::string sym;
  long offset;
};

typedef std::variant<OffsetSym, char> RODataItem;

struct MCGlobal {
  std::string name;
  llvm::Align align;
  std::string section;
  std::vector<RODataItem> data;
};

class MCFunction {
  std::string name;
  unsigned label_cnt{0};

public:
  std::vector<MCBasicBlock> BBs;
  std::vector<MCGlobal> MCglobals;

  MCFunction() {
    MCGlobal g{
        .name = "__stack_chk_guard",
        .align = llvm::Align(8),
        .section = ".rodata",
        // FIXME -- use symbolic data here? does this matter?
        .data = {'7', '7', '7', '7', '7', '7', '7', '7'},
    };
    MCglobals.push_back(g);
  }

  void setName(const std::string &_name) {
    name = _name;
  }

  MCBasicBlock *addBlock(const std::string &b_name) {
    return &BBs.emplace_back(b_name);
  }

  std::string getName() {
    return name;
  }

  std::string getLabel() {
    return name + std::to_string(++label_cnt);
  }

  MCBasicBlock *findBlockByName(const std::string &b_name) {
    for (auto &bb : BBs)
      if (bb.getName() == b_name)
        return &bb;
    return nullptr;
  }

  void checkEntryBlock(unsigned);
};

/*
 * We're overriding MCStreamerWrapper to generate an MCFunction from
 * assembly. MCStreamerWrapper provides callbacks to handle different
 * parts of the assembly file. The callbacks that we're using right
 * now are all emit* functions.
 */
class MCStreamerWrapper final : public llvm::MCStreamer {
  enum ASMLine { none = 0, label = 1, non_term_instr = 2, terminator = 3 };

private:
  const llvm::MCInstrAnalysis &IA;
  MCBasicBlock *curBB{nullptr};
  unsigned prev_line{0};
  llvm::Align curAlign;
  std::string curSym;
  std::string curSec;
  bool FunctionEnded = false;
  unsigned curDebugLine = 0;
  std::vector<RODataItem> curROData;
  unsigned SentinelNOP;
  std::unordered_map<unsigned, llvm::Instruction *> &lineMap;
  std::ostream *out;

public:
  MCFunction MF;
  unsigned cnt{0};

  // set while parsing a source-side inline asm block. bytes emitted into
  // a code section there would be executed as instructions, which the
  // lifter can't see, so they're rejected rather than dropped
  bool rejectDataInCode{false};
  void checkDataInCode(const char *directive) {
    auto *sec = getCurrentSectionOnly();
    if (!rejectDataInCode || !sec || !sec->isText())
      return;
    *out << "\nERROR: inline asm: data (" << directive
         << ") in a code section is not supported\n\n";
    out->flush();
    exit(-1);
  }

  virtual void emitULEB128Value(const llvm::MCExpr *Value) override {
    checkDataInCode(".uleb128");
  }

  virtual void emitSLEB128Value(const llvm::MCExpr *Value) override {
    checkDataInCode(".sleb128");
  }

  // .fill with a size; MCStreamer ignores these, and so do we, except in
  // code
  virtual void emitFill(const llvm::MCExpr &NumValues, int64_t Size,
                        int64_t Expr, llvm::SMLoc Loc) override {
    checkDataInCode(".fill");
  }
  using llvm::MCStreamer::emitFill;

  // The CFA directives, recorded in order, so the lifter can work out
  // how deep the function's stack frame goes. Register numbers are
  // DWARF numbers, as the asm parser delivers them.
  struct CFIEvent {
    enum Kind {
      DefCfa,
      DefCfaOffset,
      AdjustCfaOffset,
      DefCfaRegister,
      Escape,
      RememberState,
      RestoreState,
      Unsupported,
    };
    Kind kind;
    int64_t reg{0};
    int64_t offset{0};
    std::string bytes;
  };
  std::vector<CFIEvent> CFIEvents;
  unsigned numCFIStartProcs{0};

  MCStreamerWrapper(llvm::MCContext &Context, const llvm::MCInstrAnalysis &IA,
                    llvm::MCInstPrinter &InstPrinter, llvm::MCRegisterInfo &MRI,
                    unsigned SentinelNOP,
                    std::unordered_map<unsigned, llvm::Instruction *> &lineMap,
                    std::ostream *out)
      : MCStreamer{Context}, IA{IA}, SentinelNOP{SentinelNOP}, lineMap{lineMap},
        out{out} {}

  void addConstant() {
    if (curROData.empty())
      return;

    MCGlobal g{
        .name = curSym,
        .align = curAlign,
        .section = curSec,
        .data = curROData,
    };
    MF.MCglobals.emplace_back(g);
    curROData.clear();
  }

  // We only want to intercept the emission of new instructions.
  virtual void
  emitInstruction(const llvm::MCInst &Inst,
                  const llvm::MCSubtargetInfo & /* unused */) override;

  std::string attrName(llvm::MCSymbolAttr A) {
    switch (A) {
    case llvm::MCSA_ELF_TypeFunction:
      return "ELF function";
    case llvm::MCSA_ELF_TypeObject:
      return "ELF object";
    case llvm::MCSA_Global:
      return "global";
    default:
      assert(false && "unknown symbol attribute");
    }
  }

  virtual bool emitSymbolAttribute(llvm::MCSymbol *Symbol,
                                   llvm::MCSymbolAttr Attribute) override {
    debug() << "[emitSymbolAttribute '" << Symbol->getName().str() << "']\n";
    if (false) {
      *out << "  Common? " << Symbol->isCommon() << "\n";
      *out << "  Variable? " << Symbol->isVariable() << "\n";
    }
    return true;
  }

  virtual void emitSymbolDesc(llvm::MCSymbol *Symbol,
                              unsigned DescValue) override {
    debug() << "[emitSymbolDesc '" << Symbol->getName().str() << "']\n";
  }

  virtual void emitCommonSymbol(llvm::MCSymbol *Symbol, uint64_t Size,
                                llvm::Align ByteAlignment) override;

  virtual void emitBytes(llvm::StringRef Data) override;

  virtual void emitFill(const llvm::MCExpr &NumBytes, uint64_t FillValue,
                        llvm::SMLoc Loc) override;

  virtual void emitZerofill(llvm::MCSection *Section,
                            llvm::MCSymbol *Symbol = nullptr, uint64_t Size = 0,
                            llvm::Align ByteAlignment = llvm::Align(1),
                            llvm::SMLoc Loc = llvm::SMLoc()) override {
    debug() << "[emitZerofill " << Size << " bytes]\n";
  }

  virtual void emitELFSize(llvm::MCSymbol *Symbol,
                           const llvm::MCExpr *Value) override {
    debug() << "[emitELFSize '" << Symbol->getName().str() << "']\n";
    addConstant();
  }

  // FIXME -- we probably need a proper recursive descent parser for
  // MCExprs here
  virtual void emitValueImpl(const llvm::MCExpr *Value, unsigned Size,
                             llvm::SMLoc Loc = llvm::SMLoc()) override;

  virtual void emitValueToAlignment(llvm::Align Alignment, int64_t Fill = 0,
                                    uint8_t FillLen = 1,
                                    unsigned MaxBytesToEmit = 0) override {
    debug() << "[emitValueToAlignment= " << Alignment.value() << "]\n";
    curAlign = Alignment;
  }

  virtual void emitAssignment(llvm::MCSymbol *Symbol,
                              const llvm::MCExpr *Value) override {
    debug() << "[emitAssignment]\n";
  }

  virtual void emitDwarfLocDirective(unsigned FileNo, unsigned Line,
                                     unsigned Column, unsigned Flags,
                                     unsigned Isa, unsigned Discriminator,
                                     llvm::StringRef FileName,
                                     llvm::StringRef Comment) override {
    debug() << "[dwarf loc directive: line = " << Line << "]\n";
    curDebugLine = Line;
  }

  virtual void emitLabel(llvm::MCSymbol *Symbol, llvm::SMLoc Loc) override;

  // CFI directives are recorded and then passed on to MCStreamer, which
  // keeps its own frame bookkeeping
  void recordCFI(CFIEvent::Kind kind, int64_t reg = 0, int64_t offset = 0,
                 llvm::StringRef bytes = {}) {
    if (!FunctionEnded)
      CFIEvents.push_back({kind, reg, offset, bytes.str()});
  }

  virtual void emitCFIStartProcImpl(llvm::MCDwarfFrameInfo &Frame) override {
    ++numCFIStartProcs;
    MCStreamer::emitCFIStartProcImpl(Frame);
  }

  virtual void emitCFIDefCfa(int64_t Register, int64_t Offset,
                             llvm::SMLoc Loc) override {
    recordCFI(CFIEvent::DefCfa, Register, Offset);
    MCStreamer::emitCFIDefCfa(Register, Offset, Loc);
  }

  virtual void emitCFIDefCfaOffset(int64_t Offset, llvm::SMLoc Loc) override {
    recordCFI(CFIEvent::DefCfaOffset, 0, Offset);
    MCStreamer::emitCFIDefCfaOffset(Offset, Loc);
  }

  virtual void emitCFIAdjustCfaOffset(int64_t Adjustment,
                                      llvm::SMLoc Loc) override {
    recordCFI(CFIEvent::AdjustCfaOffset, 0, Adjustment);
    MCStreamer::emitCFIAdjustCfaOffset(Adjustment, Loc);
  }

  virtual void emitCFIDefCfaRegister(int64_t Register,
                                     llvm::SMLoc Loc) override {
    recordCFI(CFIEvent::DefCfaRegister, Register);
    MCStreamer::emitCFIDefCfaRegister(Register, Loc);
  }

  virtual void emitCFILLVMDefAspaceCfa(int64_t Register, int64_t Offset,
                                       int64_t AddressSpace,
                                       llvm::SMLoc Loc) override {
    recordCFI(CFIEvent::Unsupported);
    MCStreamer::emitCFILLVMDefAspaceCfa(Register, Offset, AddressSpace, Loc);
  }

  virtual void emitCFIEscape(llvm::StringRef Values,
                             llvm::SMLoc Loc) override {
    recordCFI(CFIEvent::Escape, 0, 0, Values);
    MCStreamer::emitCFIEscape(Values, Loc);
  }

  virtual void emitCFIRememberState(llvm::SMLoc Loc) override {
    recordCFI(CFIEvent::RememberState);
    MCStreamer::emitCFIRememberState(Loc);
  }

  virtual void emitCFIRestoreState(llvm::SMLoc Loc) override {
    recordCFI(CFIEvent::RestoreState);
    MCStreamer::emitCFIRestoreState(Loc);
  }

  std::string findTargetLabel(llvm::MCInst &Inst) {
    auto num_operands = Inst.getNumOperands();
    for (unsigned i = 0; i < num_operands; ++i) {
      auto op = Inst.getOperand(i);
      if (op.isExpr()) {
        auto expr = op.getExpr();
        if (expr->getKind() == llvm::MCExpr::ExprKind::SymbolRef) {
          const llvm::MCSymbolRefExpr &SRE = cast<llvm::MCSymbolRefExpr>(*expr);
          const llvm::MCSymbol &Sym = SRE.getSymbol();
          return Sym.getName().str();
        }
      }
    }
    assert(false && "could not find target label in arm branch instruction");
  }

  // Make sure that we have an entry label with no predecessors
  void checkEntryBlock(unsigned jumpOpcode) {
    MF.checkEntryBlock(jumpOpcode);
  }

  // Fill in the CFG
  void generateSuccessors();

  // Remove empty basic blocks, including .Lfunc_end
  void removeEmptyBlocks() {
    erase_if(MF.BBs, [](MCBasicBlock bb) { return bb.empty(); });
  }
};

} // end namespace lifter
