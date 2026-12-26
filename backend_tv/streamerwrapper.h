#pragma once

#include "llvm/BinaryFormat/ELF.h"
#include "llvm/MC/MCContext.h"
#include "llvm/MC/MCInstrAnalysis.h"
#include "llvm/MC/MCSectionELF.h"
#include "llvm/MC/MCStreamer.h"
#include "llvm/MC/MCSymbol.h"
#include "llvm/Support/LEB128.h"

#include "backend_tv/lifter.h"

#include <set>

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

// count copies of one byte, from .zero, .space, or .fill. kept as a run
// rather than as count chars: a .zero can be hundreds of megabytes
struct FillRun {
  uint64_t count;
  char value;
};

// a value of size bytes computed from the addresses of the function's
// code labels, such as a jump table entry: .word .LBB0_3 (RV64) or
// .byte (.LBB0_3-.LBB0_1)>>2 (AArch64). it's evaluated when the global
// is lifted, once the layout of the code is known (see MCFunction)
struct LabelExpr {
  const llvm::MCExpr *expr;
  unsigned size;
};

typedef std::variant<OffsetSym, char, FillRun, LabelExpr> RODataItem;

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

  // the layout of the code: each code label's offset from the start of
  // the function, the function's size, and the largest alignment that
  // any part of it asks for. the function is taken to start at a
  // multiple of that alignment, which makes the padding of every
  // alignment directive inside it known. layoutError, when not empty,
  // says why the offsets are unknown (an instruction of unknown size)
  llvm::StringMap<uint64_t> labelOffsets;
  uint64_t codeSize{0};
  llvm::Align codeAlign;
  std::string layoutError;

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

  // add an entry block that jumps to the block called `start`
  void checkEntryBlock(unsigned jumpOpcode, const std::string &start,
                       llvm::MCContext &);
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
  const llvm::MCInstrInfo &MCII;
  MCBasicBlock *curBB{nullptr};
  // the offset of the next instruction from the start of the function;
  // see MCFunction::labelOffsets
  uint64_t codeOff{0};

  // the padding that an alignment directive puts in the function's code
  void alignCode(llvm::Align A, unsigned MaxBytes) {
    uint64_t pad = llvm::alignTo(codeOff, A) - codeOff;
    if (MaxBytes != 0 && pad > MaxBytes)
      return;
    codeOff += pad;
    MF.codeAlign = std::max(MF.codeAlign, A);
  }

  // an alignment directive with a fill value pads with that value, even in
  // code, so reaching the padding would execute it. without one, the
  // assembler pads code with nops
  void checkCodeFill(llvm::Align A);

  bool inFunctionCode() {
    return codeSec.first && !FunctionEnded && getCurrentSection() == codeSec;
  }

  // does the expression mention one of the function's code labels?
  bool refersToCodeLabel(const llvm::MCExpr *E);
  // how many times the expression counts a code address, if it's a
  // constant plus a multiple of one: what a LabelExpr can hold
  std::optional<int64_t> codeLabelCoeff(const llvm::MCExpr *E);
  ASMLine prev_line{ASMLine::none};
  // the global being collected: the label that starts it, the section
  // it's in, its alignment, and its bytes so far. curSym is empty when
  // there's no label to attach data to, e.g. right after a section
  // switch; data emitted then is dropped.
  std::string curSym;
  std::string curSec;
  bool curReadOnly{false};
  llvm::Align curAlign;
  // what's known about where we are in the current section: posOff bytes
  // past a point that's a multiple of posBase. a label's alignment comes
  // from this, so a label that follows another global without a .p2align
  // of its own -- as the second of two constant pool entries in a
  // .rodata.cst section does -- gets the alignment that its position
  // implies. anything we can't follow the size of resets it to nothing
  // known
  llvm::Align posBase;
  uint64_t posOff{0};

  llvm::Align posAlign() const {
    if (posOff == 0)
      return posBase;
    return std::min(posBase, llvm::Align(posOff & -posOff));
  }

  void advancePos(uint64_t bytes) {
    posOff += bytes;
  }

  void forgetPos() {
    posBase = llvm::Align(1);
    posOff = 0;
  }

  // the position after an alignment directive. MaxBytes says to skip the
  // padding if it would take more than that many bytes; 0 means no limit
  void alignPos(llvm::Align A, unsigned MaxBytes) {
    if (A <= posAlign())
      return;
    if (A <= posBase) {
      // the padding is known exactly
      uint64_t pad = llvm::alignTo(posOff, A) - posOff;
      if (MaxBytes == 0 || pad <= MaxBytes)
        posOff += pad;
      return;
    }
    if (MaxBytes == 0 || MaxBytes >= A.value() - 1) {
      // whatever the padding is, it's applied
      posBase = A;
      posOff = 0;
      return;
    }
    // the padding may or may not be applied; either way, the position
    // stays as aligned as it is now
    posBase = posAlign();
    posOff = 0;
  }
  // the function's code: its symbol (the first code label, if the
  // constructor wasn't given one), and the section and subsection it's
  // in. the function ends at its symbol's .size; code anywhere else isn't
  // laid out after the code before it, so it can't be modeled as a
  // continuation of it
  std::string funcSym;
  // false for inline asm, where funcSym is just the first label
  const bool liftingFunction;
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
    for (auto &item : curROData) {
      if (std::holds_alternative<char>(item))
        off += 1;
      else if (auto *run = std::get_if<FillRun>(&item))
        off += run->count;
      else if (auto *le = std::get_if<LabelExpr>(&item))
        off += le->size;
      else
        off += 8;
    }
    return off;
  }

  // called before appending data to the global being collected: emit the
  // padding of the alignment directives since its last data. the global
  // starts at a multiple of curAlign, so the padding is known exactly when
  // the directive asks for no more alignment than that
  void flushPadding() {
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
  // and the like don't, so their bytes and labels are skipped. both
  // targets are ELF
  bool isAllocated(const llvm::MCSection *sec) {
    if (!sec)
      return false;
    assert(getContext().getObjectFileType() == llvm::MCContext::IsELF);
    return static_cast<const llvm::MCSectionELF *>(sec)->getFlags() &
           llvm::ELF::SHF_ALLOC;
  }

  bool isReadOnly(const llvm::MCSection *sec) {
    auto name = sec->getName();
    if (name.starts_with(".data.rel.ro"))
      return true;
    assert(getContext().getObjectFileType() == llvm::MCContext::IsELF);
    return !(static_cast<const llvm::MCSectionELF *>(sec)->getFlags() &
             llvm::ELF::SHF_WRITE);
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

  // symbols that .set (or .equ, or sym = value) gives a value. we don't
  // follow the assignments, so the lifter rejects any use of such a symbol,
  // before or after the assignment: the assembler applies it to both
  std::set<std::string> assignedSymbols;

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

  // a constant LEB128 value becomes its encoded bytes. any other value
  // (such as a label difference) would need the final layout, so it's
  // rejected: dropping it from a global would shift everything after it
  void emitLEB128(const llvm::MCExpr *Value, bool isSigned) {
    const char *directive = isSigned ? ".sleb128" : ".uleb128";
    checkDataInCode(directive);
    if (!collectingData())
      return;
    auto *ce = llvm::dyn_cast<llvm::MCConstantExpr>(Value);
    if (!ce)
      error(std::string(directive) + " with a non-constant value is not "
                                     "supported");
    uint8_t buf[16];
    unsigned len = isSigned ? llvm::encodeSLEB128(ce->getValue(), buf)
                            : llvm::encodeULEB128(ce->getValue(), buf);
    emitBytes(llvm::StringRef(reinterpret_cast<const char *>(buf), len));
  }

  virtual void emitULEB128Value(const llvm::MCExpr *Value) override {
    emitLEB128(Value, /*isSigned=*/false);
  }

  virtual void emitSLEB128Value(const llvm::MCExpr *Value) override {
    emitLEB128(Value, /*isSigned=*/true);
  }

  virtual void emitValueToOffset(const llvm::MCExpr *Offset,
                                 unsigned char Value,
                                 llvm::SMLoc Loc) override {
    if (collectingData())
      error(".org is not supported");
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

  // funcSym is the symbol of the function to lift; if it's empty, the code
  // starts at its first label, whatever that is
  MCStreamerWrapper(llvm::MCContext &Context, const llvm::MCInstrAnalysis &IA,
                    const llvm::MCInstrInfo &MCII,
                    std::unordered_map<unsigned, llvm::Instruction *> &lineMap,
                    std::ostream *out, std::string funcSym)
      : MCStreamer{Context}, IA{IA}, MCII{MCII}, funcSym{std::move(funcSym)},
        liftingFunction{!this->funcSym.empty()},
        lineMap{lineMap}, out{out} {}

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
    // we may be returning to a section we were in before, so its position
    // isn't known
    forgetPos();
    MCStreamer::changeSection(Section, Subsection);
  }

  virtual void finishImpl() override {
    addConstant();
    // a function without a .size ends with the input
    if (!FunctionEnded)
      MF.codeSize = codeOff;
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

  virtual void emitCommonSymbol(llvm::MCSymbol *Symbol, uint64_t Size,
                                llvm::Align ByteAlignment) override;

  virtual void emitBytes(llvm::StringRef Data) override;

  virtual void emitFill(const llvm::MCExpr &NumBytes, uint64_t FillValue,
                        llvm::SMLoc Loc) override;

  virtual void emitELFSize(llvm::MCSymbol *Symbol,
                           const llvm::MCExpr *Value) override {
    debug() << "[emitELFSize '" << Symbol->getName().str() << "']\n";
    addConstant();
    if (!funcSym.empty() && Symbol->getName() == funcSym && !FunctionEnded) {
      FunctionEnded = true;
      MF.codeSize = codeOff;
    }
  }

  // only a bare symbol and a single level of symbol+constant or
  // symbol-constant are modeled; anything else is rejected. Forms that
  // still reduce to symbol+offset -- commuted (8+g), nested (g+4+4), or
  // a .set symbol (see assignedSymbols) -- would need a
  // recursive walk over the MCExpr, but codegen emits only the flat
  // form, so they arise only in hand-written --asm-input
  virtual void emitValueImpl(const llvm::MCExpr *Value, unsigned Size,
                             llvm::SMLoc Loc = llvm::SMLoc()) override;

  virtual void emitValueToAlignment(llvm::Align Alignment, int64_t Fill = 0,
                                    uint8_t FillLen = 1,
                                    unsigned MaxBytesToEmit = 0) override {
    debug() << "[emitValueToAlignment= " << Alignment.value() << "]\n";
    if (inFunctionCode()) {
      checkCodeFill(Alignment);
      alignCode(Alignment, MaxBytesToEmit);
    }
    // moves the position, which the next label takes its alignment from;
    // and pads the global being collected, if more of its data follows
    alignPos(Alignment, MaxBytesToEmit);
    if (collectingData() && !curSym.empty())
      pendingPadding.push_back({Alignment, Fill, FillLen, MaxBytesToEmit});
  }

  // .p2align in a code section. the padding is executable (nops), so it
  // matters only to the layout of the code
  virtual void emitCodeAlignment(llvm::Align Alignment,
                                 const llvm::MCSubtargetInfo &STI,
                                 unsigned MaxBytesToEmit = 0) override {
    debug() << "[emitCodeAlignment= " << Alignment.value() << "]\n";
    if (inFunctionCode())
      alignCode(Alignment, MaxBytesToEmit);
  }

  virtual void emitAssignment(llvm::MCSymbol *Symbol,
                              const llvm::MCExpr *Value) override {
    debug() << "[emitAssignment]\n";
    assignedSymbols.insert(Symbol->getName().str());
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

  virtual void emitCFIEscape(llvm::StringRef Values, llvm::SMLoc Loc) override {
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
    if (!MF.findBlockByName(funcSym))
      error("the assembly doesn't define the function '" + funcSym + "'");
    MF.checkEntryBlock(jumpOpcode, funcSym, getContext());
  }

  // Fill in the CFG
  void generateSuccessors();
};

} // end namespace lifter
