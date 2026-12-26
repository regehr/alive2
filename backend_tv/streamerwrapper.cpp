#include "backend_tv/streamerwrapper.h"

using namespace std;
using namespace llvm;
using namespace lifter;

void MCFunction::checkEntryBlock(unsigned jumpOpcode, const string &start,
                                 MCContext &Ctx) {
  // LLVM doesn't let the entry block be a jump target, but assembly
  // does; we can fix that up by adding an extra block at the start
  // of the function. simplifyCFG will clean this up when it's not
  // needed.
  assert(!BBs.empty() && "expected at least one block");
  auto *startSym = Ctx.getOrCreateSymbol(start);
  BBs.emplace(BBs.begin(), EntryName);
  MCInst jmp_instr;
  jmp_instr.setOpcode(jumpOpcode);
  jmp_instr.addOperand(
      MCOperand::createExpr(MCSymbolRefExpr::create(startSym, Ctx)));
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
  checkCodePlacement();

  if (prev_line == ASMLine::terminator) {
    // a quoted label could have taken the name already
    std::string name;
    do
      name = MF.getLabel();
    while (MF.findBlockByName(name));
    curBB = MF.addBlock(name);
  }

  // line 0, and any line not in the map, says nothing about where the
  // instruction came from
  auto found = lineMap.find(curDebugLine);
  Instruction *LLVMInst = found == lineMap.end() ? nullptr : found->second;
  SMLoc Loc = SMLoc::getFromPointer((char *)LLVMInst);
  MCInst i(Inst);
  i.setLoc(Loc);
  curBB->addInst(i);
  // the position in the section isn't tracked past code; nothing that
  // comes after code in its section needs it. the offset within the
  // function is, for the values of code labels
  forgetPos();
  if (unsigned size = MCII.get(Inst.getOpcode()).getSize()) {
    codeOff += size;
  } else if (MF.layoutError.empty()) {
    MF.layoutError = "the size of the instruction '" +
                     std::string(MCII.getName(Inst.getOpcode())) +
                     "' is not known";
  }

  prev_line =
      IA.isTerminator(Inst) ? ASMLine::terminator : ASMLine::non_term_instr;

  debug() << cnt++ << "  : ";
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
  if (!collectingData()) {
    debug() << "skipping emitValue in a section that isn't loaded\n";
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
    error("unsupported " + std::to_string(Size) +
          "-byte symbolic value emitted into section '" + curSectionName() +
          "'");
  };
  // anything we can't model has to stop us: leaving it out of the global
  // would move everything after it
  auto unsupported = [&](const char *what) {
    Value->dump();
    error(std::string("unsupported ") + what + " emitted into section '" +
          curSectionName() + "'");
  };
  flushPadding();
  // a value computed from code addresses -- a jump table entry -- can't
  // be evaluated until the layout of the code is known. it has to be a
  // constant plus at most one code address. a pointer-sized code address
  // (plus a constant) may also be a pointer to the function, and stays
  // one; anything else is rejected below
  // the function's own symbol, alone, is the address of the function,
  // which the lifter models as a pointer and not as a code address
  auto plainSymbol = [&]() -> const MCSymbol * {
    const MCExpr *E = Value;
    if (auto *BE = dyn_cast<MCBinaryExpr>(E);
        BE && isa<MCConstantExpr>(BE->getRHS()) &&
        (BE->getOpcode() == MCBinaryExpr::Add ||
         BE->getOpcode() == MCBinaryExpr::Sub))
      E = BE->getLHS();
    auto *SR = dyn_cast<MCSymbolRefExpr>(E);
    return SR ? &SR->getSymbol() : nullptr;
  };
  auto *plain = plainSymbol();
  auto n = refersToCodeLabel(Value) ? codeLabelCoeff(Value) : std::nullopt;
  if (n && (*n == 0 || *n == 1) && !(plain && Size == 8) &&
      !(plain && plain->getName() == funcSym)) {
    debug() << "[emitValue of a code label expression]\n";
    curROData.push_back(RODataItem{LabelExpr{Value, Size}});
    advancePos(Size);
    return;
  }
  if (auto SR = dyn_cast<MCSymbolRefExpr>(Value)) {
    requirePointerWidth();
    const MCSymbol &Sym = SR->getSymbol();
    std::string name{Sym.getName()};
    debug() << "[emitValue MCSymbolRefExpr= " << name << "]\n";
    OffsetSym s{name, 0};
    curROData.push_back(RODataItem{s});
    advancePos(Size);
  } else if (isa<MCConstantExpr>(Value)) {
    unsupported("constant expression");
  } else if (isa<MCUnaryExpr>(Value)) {
    unsupported("unary expression");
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
      unsupported("relocatable expression");
    }
    requirePointerWidth();
    // negate in uint64_t so that symbol - INT64_MIN wraps instead of
    // overflowing; addresses are computed mod 2^64 anyway
    int64_t C = RHS->getValue();
    int64_t off = isSub ? (int64_t)(0 - (uint64_t)C) : C;
    OffsetSym s{(std::string)LHS->getSymbol().getName(), off};
    curROData.push_back(RODataItem{s});
    advancePos(Size);
  } else if (isa<MCTargetExpr>(Value)) {
    unsupported("target-specific expression");
  } else if (isa<MCSpecifierExpr>(Value)) {
    // e.g. %pltpcrel(f) in a relative vtable: a PC-relative offset,
    // which our symbol+constant representation can't express
    unsupported("relocation specifier expression");
  } else {
    unsupported("expression");
  }
}

void MCStreamerWrapper::checkCodeFill(Align A) {
  // code is always this aligned, so there is never any padding
  if (A <= Align(getContext().getTargetTriple().isAArch64() ? 4 : 2))
    return;
  // nothing falls through into the padding after a barrier, such as a
  // return or an unconditional branch
  if (prev_line == ASMLine::terminator &&
      MCII.get(curBB->getInstrs().back().getOpcode()).isBarrier())
    return;
  error("an alignment directive with a fill value, in code that can fall "
        "through to the padding, is not supported");
}

void MCStreamerWrapper::emitLabel(MCSymbol *Symbol, SMLoc Loc) {
  auto *sec = getCurrentSectionOnly();
  std::string secName = sec->getName().str();
  std::string lab = Symbol->getName().str();
  debug() << "[emitLabel '" << lab << "' in section '" << secName << "']\n";

  // define the symbol, as MCStreamer::emitLabel() would. the asm parser
  // insists that directional labels -- 1: referenced as 1b or 1f, common
  // in inline asm -- end up defined
  if (Symbol->isUndefined() && !Symbol->isVariable())
    Symbol->setFragment(&sec->getDummyFragment());

  if (!isAllocated(sec)) {
    debug() << "  skipping label in a section that isn't loaded\n";
    return;
  }

  addConstant();

  // the label is as aligned as its position in the section is known to
  // be: by a .p2align before it, or by the size of what came between the
  // last .p2align and it
  curAlign = posAlign();
  curSym = lab;
  curSec = secName;
  curReadOnly = isReadOnly(sec);

  // only code labels start blocks; a data label, such as a constant
  // pool's, names a global
  if (!sec->isText())
    return;

  // a code label after the end starts nothing: any code that follows it
  // is rejected
  if (FunctionEnded)
    return;
  checkCodePlacement();
  // a real label can't be defined twice, so a clash is with a block name
  // the lifter made up
  if (MF.findBlockByName(lab))
    error("the label '" + lab + "' clashes with a name the lifter uses");
  if (!codeSec.first) {
    if (funcSym.empty())
      funcSym = lab;
    codeSec = getCurrentSection();
  }
  // the block may stay empty, e.g. when another label follows at once;
  // an empty block just falls through to the next one
  curBB = MF.addBlock(lab);
  MF.labelOffsets[lab] = codeOff;
  prev_line = ASMLine::label;
}

std::optional<int64_t> MCStreamerWrapper::codeLabelCoeff(const MCExpr *E) {
  switch (E->getKind()) {
  case MCExpr::Constant:
    return 0;
  case MCExpr::SymbolRef:
    if (cast<MCSymbolRefExpr>(E)->getSpecifier())
      return std::nullopt;
    if (MF.labelOffsets.contains(
            cast<MCSymbolRefExpr>(E)->getSymbol().getName()))
      return 1;
    return std::nullopt;
  case MCExpr::Unary: {
    auto *UE = cast<MCUnaryExpr>(E);
    auto n = codeLabelCoeff(UE->getSubExpr());
    if (!n)
      return std::nullopt;
    switch (UE->getOpcode()) {
    case MCUnaryExpr::Plus:
      return n;
    case MCUnaryExpr::Minus:
      return -*n;
    case MCUnaryExpr::Not:
      return *n == 0 ? n : std::nullopt;
    case MCUnaryExpr::LNot:
      return std::nullopt;
    }
    return std::nullopt;
  }
  case MCExpr::Binary: {
    auto *BE = cast<MCBinaryExpr>(E);
    auto l = codeLabelCoeff(BE->getLHS()), r = codeLabelCoeff(BE->getRHS());
    if (!l || !r)
      return std::nullopt;
    switch (BE->getOpcode()) {
    case MCBinaryExpr::Add:
      return *l + *r;
    case MCBinaryExpr::Sub:
      return *l - *r;
    case MCBinaryExpr::Mul:
    case MCBinaryExpr::Div:
    case MCBinaryExpr::Mod:
    case MCBinaryExpr::Shl:
    case MCBinaryExpr::AShr:
    case MCBinaryExpr::LShr:
    case MCBinaryExpr::And:
    case MCBinaryExpr::Or:
    case MCBinaryExpr::Xor:
      if (*l == 0 && *r == 0)
        return 0;
      return std::nullopt;
    default:
      return std::nullopt;
    }
  }
  default:
    return std::nullopt;
  }
}

bool MCStreamerWrapper::refersToCodeLabel(const MCExpr *E) {
  switch (E->getKind()) {
  case MCExpr::Constant:
    return false;
  case MCExpr::SymbolRef:
    return MF.labelOffsets.contains(
        cast<MCSymbolRefExpr>(E)->getSymbol().getName());
  case MCExpr::Unary:
    return refersToCodeLabel(cast<MCUnaryExpr>(E)->getSubExpr());
  case MCExpr::Binary: {
    auto *BE = cast<MCBinaryExpr>(E);
    return refersToCodeLabel(BE->getLHS()) || refersToCodeLabel(BE->getRHS());
  }
  case MCExpr::Specifier:
    return refersToCodeLabel(cast<MCSpecifierExpr>(E)->getSubExpr());
  case MCExpr::Target:
    return false;
  }
  llvm_unreachable("unknown MCExpr kind");
}

void MCStreamerWrapper::generateSuccessors() {
  debug() << "generating basic block successors" << '\n';
  for (unsigned i = 0; i < MF.BBs.size(); ++i) {
    auto &cur_bb = MF.BBs[i];
    MCBasicBlock *next_bb_ptr = nullptr;
    if (i < MF.BBs.size() - 1)
      next_bb_ptr = &MF.BBs[i + 1];

    // an empty block falls through
    if (cur_bb.empty()) {
      if (next_bb_ptr)
        cur_bb.addSucc(next_bb_ptr);
      continue;
    }
    auto &last_mc_instr = cur_bb.getInstrs().back();
    if (IA.isConditionalBranch(last_mc_instr)) {
      std::string target = findTargetLabel(last_mc_instr);
      auto target_bb = MF.findBlockByName(target);
      if (!target_bb)
        error("conditional branch to '" + target +
              "', which is not a label in this function");
      cur_bb.addSucc(target_bb);
      if (next_bb_ptr)
        cur_bb.addSucc(next_bb_ptr);
    } else if (IA.isIndirectBranch(last_mc_instr)) {
      // no successor we can name; checked for and handled when lifting.
      // this has to come first: RISC-V also calls jr an unconditional
      // branch
      debug() << "indirect branch ends a block\n";
    } else if (IA.isUnconditionalBranch(last_mc_instr)) {
      std::string target = findTargetLabel(last_mc_instr);
      auto target_bb = MF.findBlockByName(target);
      // the function's own symbol also labels its first block, but a jump
      // to it is a recursive tail call, not a loop: LLVM's entry block has
      // no predecessors, so llc never branches back to it. the exception is
      // the jump that checkEntryBlock() made, in block 0
      if (liftingFunction && i != 0 && target == funcSym)
        target_bb = nullptr;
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
  if (Size > 0)
    data.push_back(RODataItem{FillRun{Size, '\0'}});
  MCGlobal g{
      .name = name,
      .align = ByteAlignment,
      .section = "common",
      .readOnly = false,
      .data = data,
  };
  MF.MCglobals.emplace_back(g);
  debug() << "[emitCommonSymbol = " << name << "]\n";
}

void MCStreamerWrapper::emitBytes(StringRef Data) {
  checkDataInCode(".byte, .inst, .ascii, or similar");
  if (!collectingData())
    return;
  auto len = Data.size();
  debug() << "[emitBytes " << len << " bytes]\n";
  flushPadding();
  for (unsigned i = 0; i < len; ++i) {
    auto rod = RODataItem{Data[i]};
    curROData.push_back(rod);
  }
  advancePos(len);
}

void MCStreamerWrapper::emitFill(const MCExpr &NumBytes, uint64_t FillValue,
                                 SMLoc Loc) {
  checkDataInCode(".space, .zero, or .fill");
  if (!collectingData())
    return;
  auto ce = dyn_cast<MCConstantExpr>(&NumBytes);
  if (!ce)
    error(".space, .zero, or .fill whose size is not a constant is not "
          "supported");
  if (FillValue >= 256)
    error(".space, .zero, or .fill with a fill value wider than a byte is "
          "not supported");
  auto bytes = ce->getValue();
  debug() << "[emitFill value = " << FillValue << ", size = " << bytes << "]\n";
  flushPadding();
  if (bytes <= 0)
    return;
  curROData.push_back(RODataItem{FillRun{(uint64_t)bytes, (char)FillValue}});
  advancePos(bytes);
}
