#pragma once

#include "llvm/BinaryFormat/ELF.h"
#include "llvm/IR/BasicBlock.h"
#include "llvm/IR/Function.h"
#include "llvm/IR/Module.h"
#include "llvm/IR/Verifier.h"
#include "llvm/MC/MCAsmInfo.h"
#include "llvm/MC/MCContext.h"
#include "llvm/MC/MCInstPrinter.h"
#include "llvm/MC/MCParser/MCTargetAsmParser.h"
#include "llvm/MC/MCSectionELF.h"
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
  // whether the program can't write it: a read-only section, or
  // .data.rel.ro, which is only written while relocating
  bool readOnly;
  std::vector<RODataItem> data;
};

class MCFunction {
  unsigned label_cnt{0};

public:
  // names of the blocks the lifter makes up start with '#', which an
  // unquoted symbol can't contain
  static constexpr const char *EntryName = "#entry";

  std::vector<MCBasicBlock> BBs;
  std::vector<MCGlobal> MCglobals;

  MCBasicBlock *addBlock(const std::string &b_name) {
    return &BBs.emplace_back(b_name);
  }

  // a name for a block that starts without a label
  std::string getLabel() {
    return "#fallthrough" + std::to_string(++label_cnt);
  }

  MCBasicBlock *findBlockByName(const std::string &b_name) {
    for (auto &bb : BBs)
      if (bb.getName() == b_name)
        return &bb;
    return nullptr;
  }

  void checkEntryBlock(unsigned, llvm::MCContext &);
};

/*
 * An MCStreamer that builds an MCFunction, and the globals defined
 * alongside it, from the callbacks the asm parser makes as it reads
 * assembly.
 */
class MCStreamerWrapper final : public llvm::MCStreamer {
  // what the most recent line of code was
  enum class ASMLine { none, label, non_term_instr, terminator };

private:
  const llvm::MCInstrAnalysis &IA;
  MCBasicBlock *curBB{nullptr};
  ASMLine prev_line{ASMLine::none};
  // the global being collected: the label that starts it, the section
  // it's in, its alignment, and its bytes so far. curSym is empty when
  // there's no label to attach data to, e.g. right after a section
  // switch; data emitted then is dropped. pendingAlign is set by the
  // most recent .p2align, and belongs to the next label
  std::string curSym;
  std::string curSec;
  bool curReadOnly{false};
  llvm::Align curAlign;
  llvm::Align pendingAlign;
  // the function's code: its symbol (the first code label), and the
  // section and subsection it's in. the function ends at its symbol's
  // .size; code anywhere else isn't laid out after the code before it,
  // so it can't be modeled as a continuation of it
  std::string funcSym;
  llvm::MCSectionSubPair codeSec{nullptr, 0};
  bool FunctionEnded = false;

  void checkCodePlacement() {
    if (FunctionEnded)
      error("code after the end of the function is not supported");
    auto cur = getCurrentSection();
    if (!codeSec.first || cur == codeSec)
      return;
    auto describe = [](llvm::MCSectionSubPair p) {
      std::string d = "'" + p.first->getName().str() + "'";
      if (p.second)
        d += " subsection " + std::to_string(p.second);
      return d;
    };
    error("code outside the function's section is not supported (" +
          describe(cur) + " rather than " + describe(codeSec) + ")");
  }
  unsigned curDebugLine = 0;
  std::vector<RODataItem> curROData;

  // alignment directives met inside the global being collected. their
  // padding is part of the global only if more of its data follows, so
  // it's materialized then (see flushPadding()); at a label, .size, or
  // section switch it's dropped, as it lies between two globals
  struct AlignRequest {
    llvm::Align align;
    int64_t fill;
    uint8_t fillLen;
    unsigned maxBytes;
  };
  std::vector<AlignRequest> pendingPadding;

  // the global's size so far, in bytes; a symbolic item is a pointer
  uint64_t curOffset() const {
    uint64_t off = 0;
    for (auto &item : curROData)
      off += std::holds_alternative<char>(item) ? 1 : 8;
    return off;
  }

  // called before appending data to the global being collected: emit the
  // padding of the alignment directives since its last data. the global
  // starts at a multiple of curAlign, so the padding is known exactly when
  // the directive asks for no more alignment than that
  void flushPadding() {
    // data came between the last .p2align and the next label, so that
    // label isn't aligned by it
    pendingAlign = llvm::Align(1);
    if (curSym.empty()) {
      pendingPadding.clear();
      return;
    }
    for (auto &req : pendingPadding) {
      if (req.align > curAlign)
        error("an alignment directive inside '" + curSym + "' asks for " +
              std::to_string(req.align.value()) +
              "-byte alignment, but its start is only known to be " +
              std::to_string(curAlign.value()) +
              "-byte aligned, so the padding can't be determined");
      uint64_t off = curOffset();
      uint64_t pad = llvm::alignTo(off, req.align) - off;
      if (req.maxBytes != 0 && pad > req.maxBytes)
        continue;
      if (req.fillLen == 0 || pad % req.fillLen != 0)
        error("an alignment directive inside '" + curSym +
              "' pads with a fill value that doesn't divide the padding");
      // both targets are little-endian
      for (uint64_t i = 0; i < pad; ++i)
        curROData.push_back(
            RODataItem{(char)((uint64_t)req.fill >> (8 * (i % req.fillLen)))});
    }
    pendingPadding.clear();
  }

  // does data in this section end up in memory? debug info, .comment,
  // and the like don't, so their bytes and labels are skipped
  bool isAllocated(const llvm::MCSection *sec) {
    if (!sec)
      return false;
    if (getContext().getObjectFileType() == llvm::MCContext::IsELF)
      return static_cast<const llvm::MCSectionELF *>(sec)->getFlags() &
             llvm::ELF::SHF_ALLOC;
    return !sec->getName().starts_with(".debug");
  }

  bool isReadOnly(const llvm::MCSection *sec) {
    auto name = sec->getName();
    if (name.starts_with(".data.rel.ro"))
      return true;
    if (getContext().getObjectFileType() == llvm::MCContext::IsELF)
      return !(static_cast<const llvm::MCSectionELF *>(sec)->getFlags() &
               llvm::ELF::SHF_WRITE);
    return sec->isText() || name.starts_with(".rodata");
  }

  bool collectingData() {
    return isAllocated(getCurrentSectionOnly());
  }

  std::string curSectionName() {
    auto *sec = getCurrentSectionOnly();
    return sec ? sec->getName().str() : "";
  }

  std::unordered_map<unsigned, llvm::Instruction *> &lineMap;
  std::ostream *out;

  unsigned cnt{0};

public:
  MCFunction MF;

  // bytes emitted into a code section would be executed as instructions,
  // which the lifter can't see, so they're rejected rather than dropped.
  // set while parsing a source-side inline asm block, to say so in the
  // error message
  bool inInlineAsm{false};

  [[noreturn]] void error(const std::string &msg) {
    *out << "\nERROR: " << msg << "\n\n";
    out->flush();
    exit(-1);
  }

  void checkDataInCode(const char *directive) {
    auto *sec = getCurrentSectionOnly();
    if (!sec || !sec->isText())
      return;
    *out << "\nERROR: " << (inInlineAsm ? "inline asm: " : "") << "data ("
         << directive << ") in a code section is not supported\n\n";
    out->flush();
    exit(-1);
  }

  virtual void emitULEB128Value(const llvm::MCExpr *Value) override {
    checkDataInCode(".uleb128");
  }

  virtual void emitSLEB128Value(const llvm::MCExpr *Value) override {
    checkDataInCode(".sleb128");
  }

  // .fill with a size. llc doesn't emit these, and we don't model them;
  // dropping one from a global would shift everything after it
  virtual void emitFill(const llvm::MCExpr &NumValues, int64_t Size,
                        int64_t Expr, llvm::SMLoc Loc) override {
    checkDataInCode(".fill");
    if (collectingData())
      error(".fill with a size is not supported");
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
                    std::unordered_map<unsigned, llvm::Instruction *> &lineMap,
                    std::ostream *out)
      : MCStreamer{Context}, IA{IA}, lineMap{lineMap},
        out{out} {}

  // finish the global being collected, if there is one. this happens at
  // its .size, at the next label, at a section switch, and at the end of
  // the input, whichever comes first
  void addConstant() {
    if (!curSym.empty() && !curROData.empty()) {
      MCGlobal g{
          .name = curSym,
          .align = curAlign,
          .section = curSec,
          .readOnly = curReadOnly,
          .data = curROData,
      };
      MF.MCglobals.emplace_back(g);
    }
    curROData.clear();
    curSym.clear();
    pendingPadding.clear();
  }

  virtual void changeSection(llvm::MCSection *Section,
                             uint32_t Subsection) override {
    addConstant();
    // a .p2align applies to the section it appears in
    pendingAlign = llvm::Align(1);
    MCStreamer::changeSection(Section, Subsection);
  }

  virtual void finishImpl() override {
    addConstant();
    MCStreamer::finishImpl();
  }

  // We only want to intercept the emission of new instructions.
  virtual void
  emitInstruction(const llvm::MCInst &Inst,
                  const llvm::MCSubtargetInfo & /* unused */) override;

  virtual bool emitSymbolAttribute(llvm::MCSymbol *Symbol,
                                   llvm::MCSymbolAttr Attribute) override {
    debug() << "[emitSymbolAttribute '" << Symbol->getName().str() << "']\n";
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
    if (!funcSym.empty() && Symbol->getName() == funcSym)
      FunctionEnded = true;
  }

  // FIXME -- we probably need a proper recursive descent parser for
  // MCExprs here
  virtual void emitValueImpl(const llvm::MCExpr *Value, unsigned Size,
                             llvm::SMLoc Loc = llvm::SMLoc()) override;

  virtual void emitValueToAlignment(llvm::Align Alignment, int64_t Fill = 0,
                                    uint8_t FillLen = 1,
                                    unsigned MaxBytesToEmit = 0) override {
    debug() << "[emitValueToAlignment= " << Alignment.value() << "]\n";
    // aligns the next label, if no data comes first; and pads the global
    // being collected, if more of its data does
    pendingAlign = Alignment;
    if (collectingData() && !curSym.empty())
      pendingPadding.push_back({Alignment, Fill, FillLen, MaxBytesToEmit});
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
    error("branch target is not a plain label");
  }

  // add an entry block, which nothing can branch to, ahead of the code
  void checkEntryBlock(unsigned jumpOpcode) {
    if (MF.BBs.empty())
      error("the assembly has no code");
    if (MF.findBlockByName(MCFunction::EntryName))
      error(std::string("the label '") + MCFunction::EntryName +
            "' is reserved");
    MF.checkEntryBlock(jumpOpcode, getContext());
  }

  // Fill in the CFG
  void generateSuccessors();
};

} // end namespace lifter
