#include "backend_tv/streamerwrapper.h"

using namespace std;
using namespace llvm;
using namespace lifter;

void MCFunction::checkEntryBlock(unsigned jumpOpcode) {
  // LLVM doesn't let the entry block be a jump target, but assembly
  // does; we can fix that up by adding an extra block at the start
  // of the function. simplifyCFG will clean this up when it's not
  // needed.
  BBs.emplace(BBs.begin(), "entry");
  MCInst jmp_instr;
  jmp_instr.setOpcode(jumpOpcode);
  jmp_instr.addOperand(MCOperand::createImm(1));
  BBs[0].addInstBegin(std::move(jmp_instr));
}

void MCStreamerWrapper::emitInstruction(const MCInst &Inst,
                                        const MCSubtargetInfo & /* unused */) {

  debug() << "MCStreamerWrapper got opcode = " << Inst.getOpcode() << "\n";

  if (prev_line == ASMLine::none) {
    // e.g. module-level inline asm that places code before any label
    *out << "\nERROR: instruction appears before any label\n\n";
    exit(-1);
  }

  if (prev_line == ASMLine::terminator)
    curBB = MF.addBlock(MF.getLabel());

  // line 0, and any line not in the map, says nothing about where the
  // instruction came from
  auto found = lineMap.find(curDebugLine);
  Instruction *LLVMInst = found == lineMap.end() ? nullptr : found->second;
  SMLoc Loc = SMLoc::getFromPointer((char *)LLVMInst);
  MCInst i(Inst);
  i.setLoc(Loc);
  curBB->addInst(i);

  prev_line =
      IA.isTerminator(Inst) ? ASMLine::terminator : ASMLine::non_term_instr;
  auto num_operands = i.getNumOperands();
  for (unsigned idx = 0; idx < num_operands; ++idx) {
    auto op = i.getOperand(idx);
    if (op.isExpr()) {
      auto expr = op.getExpr();
      if (expr->getKind() == MCExpr::ExprKind::SymbolRef) {
        const MCSymbolRefExpr &SRE = cast<MCSymbolRefExpr>(*expr);
        const MCSymbol &Sym = SRE.getSymbol();
        debug() << "target label : " << (string)Sym.getName()
             << ", offset=" << to_string(Sym.getOffset())
             << '\n'; // FIXME remove when done
      }
    }
  }

  debug() << cnt++ << "  : ";
  std::string sss;
  llvm::raw_string_ostream ss(sss);
  // Inst.dump_pretty(ss, IP, " ", MRI);
  debug() << sss;
  if (IA.isBranch(Inst))
    debug() << ": branch ";
  if (IA.isConditionalBranch(Inst))
    debug() << ": conditional branch ";
  if (IA.isUnconditionalBranch(Inst))
    debug() << ": unconditional branch ";
  if (IA.isTerminator(Inst))
    debug() << ": terminator ";
  debug() << "\n";
}

void MCStreamerWrapper::emitValueImpl(const MCExpr *Value, unsigned Size,
                                      SMLoc Loc) {
  checkDataInCode(".word, .dword, or similar");
  if (curSec.starts_with(".debug")) {
    debug() << "skipping emitValue in debug section\n";
    return;
  }
  // a symbolic item becomes a full pointer field in the lifted global (see
  // lazyAddGlobal), which matches the assembled bytes only when the value
  // was emitted at pointer width. a narrower one (.word sym, as in an RV64
  // small-code-model jump table) holds a truncated address and occupies
  // fewer bytes, so modeling it as a pointer gets both its value and the
  // offsets of everything after it wrong. reject it until widths are
  // modeled.
  auto requirePointerWidth = [&]() {
    if (Size == 8)
      return;
    Value->dump();
    *out << "\nERROR: unsupported " << Size
         << "-byte symbolic value emitted into section '" << curSec
         << "'\n\n";
    exit(-1);
  };
  if (auto SR = dyn_cast<MCSymbolRefExpr>(Value)) {
    requirePointerWidth();
    const MCSymbol &Sym = SR->getSymbol();
    std::string name{Sym.getName()};
    debug() << "[emitValue MCSymbolRefExpr= " << name << "]\n";
    OffsetSym s{name, 0};
    curROData.push_back(RODataItem{s});
  } else if (auto CE = dyn_cast<MCConstantExpr>(Value)) {
    *out << "[emitValue MCConstantExpr]\n";
    CE->dump();
    assert(false && "handle this");
  } else if (auto UE = dyn_cast<MCUnaryExpr>(Value)) {
    *out << "[emitValue MCUnaryExpr]\n";
    UE->dump();
    assert(false && "handle this");
  } else if (auto BE = dyn_cast<MCBinaryExpr>(Value)) {
    debug() << "[emitValue MCBinaryExpr]\n";
    auto *LHS = dyn_cast<MCSymbolRefExpr>(BE->getLHS());
    auto *RHS = dyn_cast<MCConstantExpr>(BE->getRHS());
    bool isAdd = BE->getOpcode() == MCBinaryExpr::Add;
    bool isSub = BE->getOpcode() == MCBinaryExpr::Sub;
    if (!LHS || !RHS || !(isAdd || isSub)) {
      // We can represent symbol+constant and symbol-constant and nothing
      // else; any other operator (e.g. symbol*constant) is not an offset
      // from the symbol, so don't reinterpret it as one. A label
      // difference, which is what XRay sled tables, pcsections and exception
      // tables emit, describes where the code landed rather than a value the
      // program can load, so there is nothing to relate it back to.
      BE->dump();
      *out << "\nERROR: unsupported relocatable expression emitted into "
              "section '" << curSec << "'\n\n";
      exit(-1);
    }
    requirePointerWidth();
    // negate in uint64_t so that symbol - INT64_MIN wraps instead of
    // overflowing; addresses are computed mod 2^64 anyway
    int64_t C = RHS->getValue();
    int64_t off = isSub ? (int64_t)(0 - (uint64_t)C) : C;
    OffsetSym s{(std::string)LHS->getSymbol().getName(), off};
    curROData.push_back(RODataItem{s});
  } else if (auto TE = dyn_cast<MCTargetExpr>(Value)) {
    *out << "[emitValue MCTargetExpr]\n";
    TE->dump();
    assert(false && "handle this");
  } else if (isa<MCSpecifierExpr>(Value)) {
    // e.g. %pltpcrel(f) in a relative vtable: a PC-relative offset,
    // which our symbol+constant representation can't express
    Value->dump();
    *out << "\nERROR: unsupported relocation specifier expression emitted "
            "into section '" << curSec << "'\n\n";
    exit(-1);
  } else {
    assert(false && "unexpected MCExpr type");
  }
}

void MCStreamerWrapper::emitLabel(MCSymbol *Symbol, SMLoc Loc) {
  auto sp = getCurrentSection();
  std::string secName = sp.first->getName().str();
  std::string lab = Symbol->getName().str();
  debug() << "[emitLabel '" << lab << "' in section '" << secName << "']\n";

  // define the symbol, as MCStreamer::emitLabel() would. the asm parser
  // insists that directional labels -- 1: referenced as 1b or 1f, common
  // in inline asm -- end up defined
  if (Symbol->isUndefined() && !Symbol->isVariable())
    Symbol->setFragment(&sp.first->getDummyFragment());

  if (secName.starts_with(".debug")) {
    debug() << "  skipping debug stuff\n";
    curSec = (std::string)sp.first->getName();
    return;
  }

  addConstant();

  curSym = Symbol->getName().str();
  curSec = (std::string)sp.first->getName();

  if (lab == ".Lfunc_end0")
    FunctionEnded = true;
  if (!FunctionEnded) {
    curBB = MF.addBlock(lab);
    MCInst nop;
    // subsequent logic can be a bit simpler if we assume each BB
    // contains at least one instruction. might need to revisit this
    // later on.
    nop.setOpcode(SentinelNOP);
    curBB->addInstBegin(std::move(nop));
    prev_line = ASMLine::label;
  }
}

void MCStreamerWrapper::generateSuccessors() {
  debug() << "generating basic block successors" << '\n';
  for (unsigned i = 0; i < MF.BBs.size(); ++i) {
    auto &cur_bb = MF.BBs[i];
    MCBasicBlock *next_bb_ptr = nullptr;
    if (i < MF.BBs.size() - 1)
      next_bb_ptr = &MF.BBs[i + 1];

    if (cur_bb.empty()) {
      debug() << "generateSuccessors, encountered basic block with 0 instructions"
           << '\n';
      continue;
    }
    auto &last_mc_instr = cur_bb.getInstrs().back();
    // handle the special case of adding where we have added a new entry block
    // with no predecessors. This is hacky because I don't know the API to
    // create an MCExpr and have to create a branch with an immediate operand
    // instead
    if (i == 0 && (IA.isUnconditionalBranch(last_mc_instr)) &&
        last_mc_instr.getOperand(0).isImm()) {
      cur_bb.addSucc(next_bb_ptr);
      continue;
    }
    if (IA.isConditionalBranch(last_mc_instr)) {
      std::string target = findTargetLabel(last_mc_instr);
      auto target_bb = MF.findBlockByName(target);
      assert(target_bb);
      cur_bb.addSucc(target_bb);
      if (next_bb_ptr)
        cur_bb.addSucc(next_bb_ptr);
    } else if (IA.isUnconditionalBranch(last_mc_instr)) {
      std::string target = findTargetLabel(last_mc_instr);
      auto target_bb = MF.findBlockByName(target);
      if (target_bb) {
        cur_bb.addSucc(target_bb);
      } else {
        debug() << "looks like a tail call to " << target << "\n";
      }
    } else if (IA.isReturn(last_mc_instr)) {
      continue;
    } else if (next_bb_ptr) {
      // add edge to next block
      cur_bb.addSucc(next_bb_ptr);
    }
  }
}

void MCStreamerWrapper::emitCommonSymbol(MCSymbol *Symbol, uint64_t Size,
                                         Align ByteAlignment) {
  vector<RODataItem> data;
  std::string name{Symbol->getName()};
  for (uint64_t i = 0; i < Size; ++i)
    data.push_back(RODataItem{'0'});
  MCGlobal g{
      .name = name,
      .align = ByteAlignment,
      .section = "common",
      .data = data,
  };
  MF.MCglobals.emplace_back(g);
  debug() << "[emitCommonSymbol = " << name << "]\n";
}

void MCStreamerWrapper::emitBytes(StringRef Data) {
  checkDataInCode(".byte, .word, .ascii, or similar");
  auto len = Data.size();
  debug() << "[emitBytes " << len << " bytes]\n";
  for (unsigned i = 0; i < len; ++i) {
    auto rod = RODataItem{Data[i]};
    curROData.push_back(rod);
  }
}

void MCStreamerWrapper::emitFill(const MCExpr &NumBytes, uint64_t FillValue,
                                 SMLoc Loc) {
  checkDataInCode(".space, .zero, or .fill");
  auto ce = dyn_cast<MCConstantExpr>(&NumBytes);
  if (ce) {
    assert(FillValue < 256);
    auto bytes = ce->getValue();
    debug() << "[emitFill value = " << FillValue << ", size = " << bytes << "]\n";
    for (int i = 0; i < bytes; ++i) {
      auto rod = RODataItem{(char)FillValue};
      curROData.push_back(rod);
    }
  } else {
    *out << "[emitFill is unknown!]\n";
  }
}
