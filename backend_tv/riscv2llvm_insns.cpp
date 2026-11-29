#include "backend_tv/mc2llvm.h"
#include "backend_tv/riscv2llvm.h"

#include "Target/RISCV/MCTargetDesc/RISCVMCAsmInfo.h"
#include "llvm/ADT/APFloat.h"
#include "llvm/ADT/APInt.h"
#include "llvm/ADT/FloatingPointMode.h"
#include "llvm/BinaryFormat/ELF.h"
#include "llvm/IR/Value.h"
#include "llvm/MC/MCAsmInfo.h"

#include <cassert>
#include <cmath>
#include <cstdint>
#include <vector>

#define GET_INSTRINFO_ENUM
#include "Target/RISCV/RISCVGenInstrInfo.inc"

#define GET_SUBTARGETINFO_ENUM
#include "Target/RISCV/RISCVGenSubtargetInfo.inc"

#define GET_REGINFO_ENUM
#include "Target/RISCV/RISCVGenRegisterInfo.inc"

using namespace std;
using namespace lifter;
using namespace llvm;

#define GEN_UNCOMPRESS_INSTR
#include "Target/RISCV/RISCVGenCompressInstEmitter.inc"

// Copied from MCTargetDesc/RISCVBaseInfo.h
enum RISCVFPRndMode {
  RNE = 0,
  RTZ = 1,
  RDN = 2,
  RUP = 3,
  RMM = 4,
  DYN = 7,
  Invalid
};

static bool isDefaultRoundingMode(int64_t mode) {
  // We assume that the dynamic rounding mode is RNE.
  return mode == RISCVFPRndMode::RNE || mode == RISCVFPRndMode::DYN;
}

Value *riscv2llvm::liftRoundedFP(Intrinsic::ID id, Type *ty,
                                 ArrayRef<Value *> operands, int64_t mode) {
  // Keep ordinary LLVM operations for the default environment, so existing
  // optimizations still apply. Explicit non-default modes need constrained FP.
  if (isDefaultRoundingMode(mode)) {
    switch (id) {
    case Intrinsic::experimental_constrained_sitofp:
      return createSIToFP(operands[0], ty);
    case Intrinsic::experimental_constrained_uitofp:
      return createUIToFP(operands[0], ty);
    case Intrinsic::experimental_constrained_fptrunc:
      return createFPTrunc(operands[0], ty);
    case Intrinsic::experimental_constrained_sqrt:
      return createSQRT(operands[0]);
    case Intrinsic::experimental_constrained_fadd:
      return createFAdd(operands[0], operands[1]);
    case Intrinsic::experimental_constrained_fsub:
      return createFSub(operands[0], operands[1]);
    case Intrinsic::experimental_constrained_fmul:
      return createFMul(operands[0], operands[1]);
    case Intrinsic::experimental_constrained_fdiv:
      return createFDiv(operands[0], operands[1]);
    case Intrinsic::experimental_constrained_fma:
      return createFusedMultiplyAdd(operands[0], operands[1], operands[2]);
    default:
      llvm_unreachable("Unhandled rounded FP operation");
    }
  }

  StringRef rounding;
  switch (mode) {
  case RISCVFPRndMode::RTZ:
    rounding = "round.towardzero";
    break;
  case RISCVFPRndMode::RDN:
    rounding = "round.downward";
    break;
  case RISCVFPRndMode::RUP:
    rounding = "round.upward";
    break;
  case RISCVFPRndMode::RMM:
    rounding = "round.tonearestaway";
    break;
  default:
    llvm_unreachable("Invalid RISC-V rounding mode");
  }

  SmallVector<Type *, 2> types{ty};
  if (id == Intrinsic::experimental_constrained_sitofp ||
      id == Intrinsic::experimental_constrained_uitofp ||
      id == Intrinsic::experimental_constrained_fptrunc)
    types.push_back(operands[0]->getType());
  auto decl = Intrinsic::getOrInsertDeclaration(LiftedModule, id, types);
  SmallVector<Value *, 5> args(operands.begin(), operands.end());
  args.push_back(MetadataAsValue::get(Ctx, MDString::get(Ctx, rounding)));
  // Floating-point exception flags are not modeled.
  args.push_back(
      MetadataAsValue::get(Ctx, MDString::get(Ctx, "fpexcept.ignore")));
  return CallInst::Create(decl, args, nextName(), LLVMBB);
}

static APFloat getFLIValue(unsigned imm, const fltSemantics &semantics) {
  assert(imm < 32 && "FLI immediate must be five bits");

  // RISC-V Unprivileged ISA, Zfa "Load-Immediate Instructions":
  // https://docs.riscv.org/reference/isa/unpriv/zfa.html#_load_immediate_instructions
  // These are the binary32 encodings from the FLI table. Entries 1, 30, and
  // 31 depend on the destination format and are handled separately.
  static constexpr uint32_t encodings[] = {
      0xbf800000, 0,          0x37800000, 0x38000000, 0x3b800000, 0x3c000000,
      0x3d800000, 0x3e000000, 0x3e800000, 0x3ea00000, 0x3ec00000, 0x3ee00000,
      0x3f000000, 0x3f200000, 0x3f400000, 0x3f600000, 0x3f800000, 0x3fa00000,
      0x3fc00000, 0x3fe00000, 0x40000000, 0x40200000, 0x40400000, 0x40800000,
      0x41000000, 0x41800000, 0x43000000, 0x43800000, 0x47000000, 0x47800000,
      0,          0,
  };

  if (imm == 1)
    return APFloat::getSmallestNormalized(semantics);
  if (imm == 30)
    return APFloat::getInf(semantics);
  if (imm == 31)
    return APFloat::getQNaN(semantics);

  APFloat value(APFloat::IEEEsingle(), APInt(32, encodings[imm]));
  if (&semantics != &APFloat::IEEEsingle()) {
    bool losesInfo;
    value.convert(semantics, APFloat::rmNearestTiesToEven, &losesInfo);
  }
  return value;
}

/// See also the helper function matchRoundingOp in
/// llvm/lib/Target/RISCV/RISCVISelLowering.cpp.
llvm::Value *riscv2llvm::liftRoundingToInt(llvm::Value *src, int64_t mode) {
  Intrinsic::ID IID;
  switch (mode) {
  case RISCVFPRndMode::DYN:
    IID = Intrinsic::rint;
    break;
  case RISCVFPRndMode::RMM:
    IID = Intrinsic::round;
    break;
  case RISCVFPRndMode::RNE:
    IID = Intrinsic::roundeven;
    break;
  case RISCVFPRndMode::RDN:
    IID = Intrinsic::floor;
    break;
  case RISCVFPRndMode::RUP:
    IID = Intrinsic::ceil;
    break;
  case RISCVFPRndMode::RTZ:
    IID = Intrinsic::trunc;
    break;
  default:
    llvm_unreachable("todo");
    break;
  }

  Function *decl =
      Intrinsic::getOrInsertDeclaration(LiftedModule, IID, src->getType());
  return CallInst::Create(decl, src, nextName(), LLVMBB);
}

void riscv2llvm::lift(MCInst &I) {
  MCInst uncompressedInst;
  if (uncompressInst(uncompressedInst, I, *STI)) {
    // Overwrite the original MCInst as CurInst is also used by helper
    // functions.
    I = uncompressedInst;
  }

  enterVTypeBlock();

  auto opcode = I.getOpcode();

  // control has to stay inside an inline asm block and leave it at the end
  if (inlineAsmMode && (opcode == RISCV::PseudoCALL ||
                        opcode == RISCV::PseudoTAIL || opcode == RISCV::JALR))
    asmError("calls, returns, and indirect jumps are not supported");
  // StringRef instStr = InstPrinter->getOpcodeName(opcode);
  auto newbb = BasicBlock::Create(Ctx, "lifter_" + nextName(), liftedFn);
  if (!LLVMBB->hasTerminator())
    createBranch(newbb);
  LLVMBB = newbb;

  auto i1ty = getIntTy(1);
  auto i8ty = getIntTy(8);
  auto i16ty = getIntTy(16);
  auto i32ty = getIntTy(32);
  auto i64ty = getIntTy(64);
  auto i128ty = getIntTy(128);
  // auto ptrTy = llvm::PointerType::get(Ctx, 0);

  switch (opcode) {

    /*
     * Standard instructions
     */

  case RISCV::C_NOP_HINT:
    break;

  case RISCV::UNIMP:
    *out << "UNIMP instruction cannot be lifted\n";
    exit(-1);
    break;

  // JAL is a direct jump when its link address is discarded.
  // C_J also represents the synthetic branch generated by checkEntryBlock.
  case RISCV::JAL:
  case RISCV::C_J: {
    /*
     * copied from ARM -- maybe move to portable code
     */
    int operand = 0;
    if (opcode == RISCV::JAL) {
      if (CurInst->getOperand(0).getReg() != RISCV::X0) {
        *out << "\nERROR: JAL with a nonzero destination register is not "
                "supported\n";
        exit(-1);
      }
      operand = 1;
    }
    BasicBlock *dst{nullptr};
    // JDR: I don't understand this
    if (CurInst->getOperand(operand).isImm()) {
      // handles the case when we add an entry block with no predecessors
      auto &dst_name = Str->MF.BBs[getImm(operand)].getName();
      dst = getBBByName(dst_name);
    } else {
      dst = getBB(CurInst->getOperand(operand));
    }
    if (dst) {
      createBranch(dst);
    } else if (inlineAsmMode) {
      asmError("a jump to a label outside the asm block is not supported");
    } else {
      // ok, if we don't have a destination block then we left this
      // dangling on purpose, with the assumption that it's a tail
      // call
      auto returnAddress = readFromReg(RISCV::X1, i64ty);
      doDirectCall();
      doReturn(returnAddress);
    }
    break;
  }

  case RISCV::PseudoCALL: {
    doDirectCall();
    break;
  }

  case RISCV::PseudoTAIL: {
    // A tail jump passes the current ra to the callee. Capture it before the
    // abstract call invalidates caller-saved registers, including ra.
    auto returnAddress = readFromReg(RISCV::X1, i64ty);
    doDirectCall();
    doReturn(returnAddress);
    break;
  }

  case RISCV::BLT:
  case RISCV::BLTU:
  case RISCV::BNE:
  case RISCV::BEQ:
  case RISCV::BGE:
  case RISCV::BGEU: {
    auto a = readFromRegOperand(0, i64ty);
    auto b = readFromRegOperand(1, i64ty);
    auto [dst_true, dst_false] = getBranchTargetsOperand(2);
    ICmpInst::Predicate pred = ICmpInst::Predicate::BAD_ICMP_PREDICATE;
    switch (opcode) {
    case RISCV::BLT:
      pred = ICmpInst::Predicate::ICMP_SLT;
      break;
    case RISCV::BLTU:
      pred = ICmpInst::Predicate::ICMP_ULT;
      break;
    case RISCV::BNE:
      pred = ICmpInst::Predicate::ICMP_NE;
      break;
    case RISCV::BEQ:
      pred = ICmpInst::Predicate::ICMP_EQ;
      break;
    case RISCV::BGE:
      pred = ICmpInst::Predicate::ICMP_SGE;
      break;
    case RISCV::BGEU:
      pred = ICmpInst::Predicate::ICMP_UGE;
      break;
    default:
      assert(false);
    }
    auto cond = createICmp(pred, a, b);
    createBranch(cond, dst_true, dst_false);
    break;
  }

  // c.add rd, rs2 is (rd, rd, rs2), the same layout as add. with rd = x0
  // it is a HINT (e.g. c.ntl.all), and updateReg() drops the write
  case RISCV::C_ADD:
  case RISCV::ADD:
  case RISCV::SUB:
  case RISCV::AND:
  case RISCV::OR:
  case RISCV::XOR:
  case RISCV::SRL:
  case RISCV::SRA:
  case RISCV::SLL: {
    auto a = readFromRegOperand(1, i64ty);
    auto b = readFromRegOperand(2, i64ty);
    Value *res{nullptr};
    switch (opcode) {
    case RISCV::C_ADD:
    case RISCV::ADD:
      res = createAdd(a, b);
      break;
    case RISCV::SUB:
      res = createSub(a, b);
      break;
    case RISCV::OR:
      res = createOr(a, b);
      break;
    case RISCV::AND:
      res = createAnd(a, b);
      break;
    case RISCV::XOR:
      res = createXor(a, b);
      break;
    case RISCV::SRL:
      res = createMaskedLShr(a, b);
      break;
    case RISCV::SRA:
      res = createMaskedAShr(a, b);
      break;
    case RISCV::SLL:
      res = createMaskedShl(a, b);
      break;
    default:
      assert(false);
    }
    updateOutputReg(res);
    break;
  }

  case RISCV::ADDW:
  case RISCV::SUBW:
  case RISCV::SRLW:
  case RISCV::SLLW:
  case RISCV::SRAW: {
    auto a = readFromRegOperand(1, i64ty);
    auto b = readFromRegOperand(2, i64ty);
    auto a32 = createTrunc(a, i32ty);
    auto b32 = createTrunc(b, i32ty);
    Value *res{nullptr};
    switch (opcode) {
    case RISCV::ADDW:
      res = createAdd(a32, b32);
      break;
    case RISCV::SUBW:
      res = createSub(a32, b32);
      break;
    case RISCV::SRLW:
      res = createMaskedLShr(a32, b32);
      break;
    case RISCV::SLLW:
      res = createMaskedShl(a32, b32);
      break;
    case RISCV::SRAW:
      res = createMaskedAShr(a32, b32);
      break;
    default:
      assert(false);
    }
    updateOutputReg(res, /*SExt=*/true);
    break;
  }

  case RISCV::LUI: {
    auto op1 = CurInst->getOperand(1);
    if (op1.isImm()) {
      auto imm = readFromImmOperand(1, 20, 64);
      auto amt = getUnsignedIntConst(12, 64);
      auto immShifted = createRawShl(imm, amt);
      updateOutputReg(immShifted);
    } else if (op1.isExpr()) {
      auto expr = op1.getExpr();
      auto rvExpr = dyn_cast<MCSpecifierExpr>(expr);
      assert(rvExpr);
      auto specifier = rvExpr->getSpecifier();
      switch (specifier) {
      case ELF::R_RISCV_HI20:
        // %lo consumers (ADDI, loads, stores) take their address from the
        // symbol, not from the base register, so the value written here
        // matters only if rd is used some other way. Write an arbitrary
        // value so that any such use makes verification fail instead of
        // silently reading a stale register.
        // FIXME: model the high bits exactly and have %lo consumers check
        // that their base register holds the matching %hi.
        updateOutputReg(
            new FreezeInst(PoisonValue::get(i64ty), nextName(), LLVMBB));
        break;
      default:
        *out << "unknown specifier: "
             << (string)MAI->getSpecifierName(specifier) << "\n";
        exit(-1);
      }
    } else {
      *out << "unhandled lui case\n";
      exit(-1);
    }
    break;
  }

  case RISCV::LB:
  case RISCV::LBU:
  case RISCV::LH:
  case RISCV::LHU:
  case RISCV::LW:
  case RISCV::LWU:
  case RISCV::LD: {
    bool sExt;
    switch (opcode) {
    case RISCV::LB:
    case RISCV::LH:
    case RISCV::LW:
    case RISCV::LD:
      sExt = true;
      break;
    case RISCV::LBU:
    case RISCV::LHU:
    case RISCV::LWU:
      sExt = false;
      break;
    default:
      assert(false);
    }
    Type *size{nullptr};
    switch (opcode) {
    case RISCV::LB:
    case RISCV::LBU:
      size = i8ty;
      break;
    case RISCV::LH:
    case RISCV::LHU:
      size = i16ty;
      break;
    case RISCV::LW:
    case RISCV::LWU:
      size = i32ty;
      break;
    case RISCV::LD:
    default:
      size = i64ty;
      break;
      assert(false);
    }
    Value *ptr = getPointerOperand();
    Value *loaded = createLoad(size, ptr);
    if (size != i64ty)
      loaded = sExt ? createSExt(loaded, i64ty) : createZExt(loaded, i64ty);
    updateOutputReg(loaded);
    break;
  }

  case RISCV::SB:
  case RISCV::SH:
  case RISCV::SW:
  case RISCV::SD: {
    Type *size{nullptr};
    switch (opcode) {
    case RISCV::SB:
      size = i8ty;
      break;
    case RISCV::SH:
      size = i16ty;
      break;
    case RISCV::SW:
      size = i32ty;
      break;
    case RISCV::SD:
      size = i64ty;
      break;
    default:
      assert(false);
    }
    auto value = readFromRegOperand(0, size);
    auto ptr = getPointerOperand();
    createStore(value, ptr);
    break;
  }

  case RISCV::ADDI: {
    if (CurInst->getOperand(2).isImm()) {
      auto a = readFromRegOperand(1, i64ty);
      auto imm = readFromImmOperand(2, 12, 64);
      updateOutputReg(createAdd(a, imm));
    } else {
      Value *ptr = getPointerFromMCExpr();
      updateOutputReg(ptr);
    }
    break;
  }

  case RISCV::SRAI:
  case RISCV::SRLI:
  case RISCV::SLLI:
  case RISCV::ANDI:
  case RISCV::XORI:
  case RISCV::ORI: {
    auto a = readFromRegOperand(1, i64ty);
    auto b = readFromImmOperand(2, 12, 64);
    Value *res{nullptr};
    switch (opcode) {
    case RISCV::ANDI:
      res = createAnd(a, b);
      break;
    case RISCV::XORI:
      res = createXor(a, b);
      break;
    case RISCV::ORI:
      res = createOr(a, b);
      break;
    case RISCV::SLLI:
      res = createMaskedShl(a, b);
      break;
    case RISCV::SRAI:
      res = createMaskedAShr(a, b);
      break;
    case RISCV::SRLI:
      res = createMaskedLShr(a, b);
      break;
    default:
      assert(false);
    }
    updateOutputReg(res);
    break;
  }

  case RISCV::ADDIW: {
    auto a = readFromRegOperand(1, i64ty);
    auto b = readFromImmOperand(2, 12, 32);
    auto a32 = createTrunc(a, i32ty);
    auto res = createAdd(a32, b);
    updateOutputReg(res, /*SExt=*/true);
    break;
  }

  case RISCV::SLLIW:
  case RISCV::SRAIW:
  case RISCV::SRLIW: {
    auto a = readFromRegOperand(1, i64ty);
    auto a32 = createTrunc(a, i32ty);
    auto imm_op = CurInst->getOperand(2);
    auto imm_int = imm_op.getImm() & ((1U << 5) - 1);
    auto imm = getUnsignedIntConst(imm_int, 32);
    Value *res{nullptr};
    switch (opcode) {
    case RISCV::SLLIW:
      res = createMaskedShl(a32, imm);
      break;
    case RISCV::SRAIW:
      res = createMaskedAShr(a32, imm);
      break;
    case RISCV::SRLIW:
      res = createMaskedLShr(a32, imm);
      break;
    default:
      assert(false);
    }
    updateOutputReg(res, /*SExt=*/true);
    break;
  }

  case RISCV::SLTU:
  case RISCV::SLT: {
    auto a = readFromRegOperand(1, i64ty);
    auto b = readFromRegOperand(2, i64ty);
    ICmpInst::Predicate pred = ICmpInst::Predicate::BAD_ICMP_PREDICATE;
    switch (opcode) {
    case RISCV::SLT:
      pred = ICmpInst::Predicate::ICMP_SLT;
      break;
    case RISCV::SLTU:
      pred = ICmpInst::Predicate::ICMP_ULT;
      break;
    default:
      assert(false);
    }
    auto res = createICmp(pred, a, b);
    auto resExt = createZExt(res, i64ty);
    updateOutputReg(resExt);
    break;
  }

  case RISCV::SLTI:
  case RISCV::SLTIU: {
    auto a = readFromRegOperand(1, i64ty);
    auto b = readFromImmOperand(2, 12, 64);
    ICmpInst::Predicate pred = ICmpInst::Predicate::BAD_ICMP_PREDICATE;
    switch (opcode) {
    case RISCV::SLTI:
      pred = ICmpInst::Predicate::ICMP_SLT;
      break;
    case RISCV::SLTIU:
      pred = ICmpInst::Predicate::ICMP_ULT;
      break;
    default:
      assert(false);
    }
    auto res = createICmp(pred, a, b);
    auto resExt = createZExt(res, i64ty);
    updateOutputReg(resExt);
    break;
  }

  case RISCV::JALR: {
    // JALR is a return, an indirect call, or an indirect tail call, told
    // apart by which register receives the link address and which one holds
    // the target.
    auto linkReg = CurInst->getOperand(0).getReg();
    auto targetReg = CurInst->getOperand(1).getReg();

    if (linkReg == RISCV::X0 && targetReg == RISCV::X1) {
      // jalr zero, ra, 0 -- the canonical return
      if (CurInst->getOperand(2).getImm() != 0) {
        *out << "\nERROR: return through JALR with a nonzero offset is not "
                "supported\n";
        exit(-1);
      }
      doReturn();
    } else if (linkReg == RISCV::X1) {
      // jalr ra, rs, 0 -- an indirect call
      doIndirectCall();
    } else if (linkReg == RISCV::X0) {
      // jr rs -- an indirect tail call. The callee inherits our return
      // address, so read ra before the abstract call invalidates it.
      auto returnAddress = readFromReg(RISCV::X1, i64ty);
      doIndirectCall();
      doReturn(returnAddress);
    } else {
      *out << "\nERROR: JALR with an unsupported link register is not "
              "supported\n";
      exit(-1);
    }
    break;
  }

    /*
     * Zicond extension instructions
     */

  case RISCV::CZERO_EQZ:
  case RISCV::CZERO_NEZ: {
    auto value = readFromRegOperand(1, i64ty);
    auto condition = readFromRegOperand(2, i64ty);
    auto zero = getUnsignedIntConst(0, 64);
    auto isZero = createICmp(ICmpInst::Predicate::ICMP_EQ, condition, zero);
    if (opcode == RISCV::CZERO_EQZ)
      updateOutputReg(createSelect(isZero, zero, value));
    else
      updateOutputReg(createSelect(isZero, value, zero));
    break;
  }

    /*
     * M extension instructions
     */

  case RISCV::MULH:
  case RISCV::MULHSU:
  case RISCV::MULHU: {
    auto a = readFromRegOperand(1, i64ty);
    auto b = readFromRegOperand(2, i64ty);
    Value *ax{nullptr}, *bx{nullptr};
    if (opcode == RISCV::MULHU)
      ax = createZExt(a, i128ty);
    else
      ax = createSExt(a, i128ty);
    if (opcode == RISCV::MULH)
      bx = createSExt(b, i128ty);
    else
      bx = createZExt(b, i128ty);
    auto res = createMul(ax, bx);
    Value *resShift{nullptr};
    if (opcode == RISCV::MULHU)
      resShift = createRawLShr(res, getUnsignedIntConst(64, 128));
    else
      resShift = createRawAShr(res, getUnsignedIntConst(64, 128));
    updateOutputReg(createTrunc(resShift, i64ty));
    break;
  }

  case RISCV::MUL:
  case RISCV::MULW: {
    auto a = readFromRegOperand(1, i64ty);
    auto b = readFromRegOperand(2, i64ty);
    Value *res{nullptr};
    switch (opcode) {
    case RISCV::MUL:
      res = createMul(a, b);
      break;
    case RISCV::MULW: {
      auto a32 = createTrunc(a, i32ty);
      auto b32 = createTrunc(b, i32ty);
      res = createMul(a32, b32);
      break;
    }
    default:
      assert(false);
    }
    updateOutputReg(res, /*SExt=*/true);
    break;
  }

  case RISCV::DIV:
  case RISCV::DIVU:
  case RISCV::DIVW:
  case RISCV::DIVUW:
  case RISCV::REM:
  case RISCV::REMU:
  case RISCV::REMW:
  case RISCV::REMUW: {
    auto a = readFromRegOperand(1, i64ty);
    auto b = readFromRegOperand(2, i64ty);
    Value *lhs{nullptr}, *rhs{nullptr};
    uint64_t size{-1UL};
    switch (opcode) {
    case RISCV::DIV:
    case RISCV::DIVU:
    case RISCV::REM:
    case RISCV::REMU:
      size = 64;
      lhs = a;
      rhs = b;
      break;
    case RISCV::DIVW:
    case RISCV::DIVUW:
    case RISCV::REMW:
    case RISCV::REMUW:
      size = 32;
      lhs = createTrunc(a, i32ty);
      rhs = createTrunc(b, i32ty);
      break;
    default:
      assert(false);
    }

    auto allOnes = getAllOnesConst(size);
    auto intMin = getSignedMinConst(size);

    Value *res{nullptr};
    switch (opcode) {
    case RISCV::DIV:
    case RISCV::DIVW:
      res = createCheckedSDiv(lhs, rhs, allOnes, intMin);
      break;
    case RISCV::DIVU:
    case RISCV::DIVUW:
      res = createCheckedUDiv(lhs, rhs, allOnes);
      break;
    case RISCV::REM:
    case RISCV::REMW:
      res = createCheckedSRem(lhs, rhs, lhs, getUnsignedIntConst(0, size));
      break;
    case RISCV::REMU:
    case RISCV::REMUW:
      res = createCheckedURem(lhs, rhs, lhs);
      break;
    default:
      assert(false);
    }
    updateOutputReg(res, /*SExt=*/true);
    break;
  }

    /*
     * B extension instructions
     */

  case RISCV::ADD_UW: {
    auto a = readFromRegOperand(1, i64ty);
    auto b = readFromRegOperand(2, i64ty);
    auto a32 = createTrunc(a, i32ty);
    auto ax = createZExt(a32, i64ty);
    auto res = createAdd(b, ax);
    updateOutputReg(res);
    break;
  }

  case RISCV::CLZ:
  case RISCV::CLZW: {
    auto a = readFromRegOperand(1, i64ty);
    auto res = createCtlz(opcode == RISCV::CLZ ? a : createTrunc(a, i32ty));
    updateOutputReg(res, /*SExt=*/true);
    break;
  }

  case RISCV::CPOP:
  case RISCV::CPOPW: {
    auto a = readFromRegOperand(1, i64ty);
    auto res = createCtPop(opcode == RISCV::CPOP ? a : createTrunc(a, i32ty));
    updateOutputReg(res, /*SExt=*/true);
    break;
  }

  case RISCV::CTZ:
  case RISCV::CTZW: {
    auto a = readFromRegOperand(1, i64ty);
    auto res = createCttz(opcode == RISCV::CTZ ? a : createTrunc(a, i32ty));
    updateOutputReg(res, /*SExt=*/true);
    break;
  }

  case RISCV::BSET:
  case RISCV::ROL:
  case RISCV::ROLW:
  case RISCV::ROR:
  case RISCV::RORW:
  case RISCV::BCLR:
  case RISCV::BEXT:
  case RISCV::BINV: {
    auto a = readFromRegOperand(1, i64ty);
    auto b = readFromRegOperand(2, i64ty);
    auto mask = getUnsignedIntConst(0b111111, 64);
    auto shamt = createAnd(b, mask);
    auto bit = createRawShl(getUnsignedIntConst(1, 64), shamt);
    Value *res{nullptr};
    switch (opcode) {
    case RISCV::BSET:
      res = createOr(a, bit);
      break;
    case RISCV::ROL:
      res = createFShl(a, a, shamt);
      break;
    case RISCV::ROLW: {
      auto a32 = createTrunc(a, i32ty);
      res = createFShl(a32, a32, createTrunc(shamt, i32ty));
      break;
    }
    case RISCV::ROR:
      res = createFShr(a, a, shamt);
      break;
    case RISCV::RORW: {
      auto a32 = createTrunc(a, i32ty);
      res = createFShr(a32, a32, createTrunc(shamt, i32ty));
      break;
    }
    case RISCV::BCLR:
      res = createAnd(a, createNot(bit));
      break;
    case RISCV::BEXT: {
      auto shifted = createMaskedLShr(a, shamt);
      res = createAnd(shifted, getUnsignedIntConst(1, 64));
      break;
    }
    case RISCV::BINV:
      res = createXor(a, bit);
      break;
    default:
      assert(false);
    }
    updateOutputReg(res, /*SExt=*/true);
    break;
  }

  case RISCV::BSETI:
  case RISCV::RORI:
  case RISCV::RORIW:
  case RISCV::BCLRI:
  case RISCV::BEXTI:
  case RISCV::BINVI:
  case RISCV::SLLI_UW: {
    // instructions with a 6-bit, unsigned immediate
    auto a = readFromRegOperand(1, i64ty);
    auto op = CurInst->getOperand(2);
    assert(op.isImm());
    auto shamt = op.getImm() & 0b111111;

    Value *res{nullptr};
    switch (opcode) {
    case RISCV::BSETI:
      res = createOr(a, getUnsignedIntConst(1UL << shamt, 64));
      break;
    case RISCV::RORI:
      res = createFShr(a, a, getUnsignedIntConst(shamt, 64));
      break;
    case RISCV::RORIW: {
      auto a32 = createTrunc(a, i32ty);
      res = createFShr(a32, a32, getUnsignedIntConst(shamt, 32));
      break;
    }
    case RISCV::BCLRI:
      res = createAnd(a, getUnsignedIntConst(~(1UL << shamt), 64));
      break;
    case RISCV::BEXTI: {
      auto shifted = createMaskedLShr(a, getUnsignedIntConst(shamt, 64));
      res = createAnd(shifted, getUnsignedIntConst(1, 64));
      break;
    }
    case RISCV::BINVI:
      res = createXor(a, getUnsignedIntConst(1UL << shamt, 64));
      break;
    case RISCV::SLLI_UW: {
      auto a32 = createTrunc(a, i32ty);
      auto ax = createZExt(a32, i64ty);
      res = createMaskedShl(ax, getUnsignedIntConst(shamt, 64));
      break;
    }
    default:
      assert(false);
    }
    updateOutputReg(res, /*SExt=*/true);
    break;
  }

  case RISCV::ORC_B: {
    auto a = readFromRegOperand(1, i64ty);

    // smear byte to LSB
    auto t1 = createRawLShr(a, getUnsignedIntConst(1, 64));
    auto t1m = createAnd(t1, getUnsignedIntConst(0x7F7F7F7F7F7F7F7F, 64));
    auto s1 = createOr(a, t1m);
    auto t2 = createRawLShr(s1, getUnsignedIntConst(2, 64));
    auto t2m = createAnd(t2, getUnsignedIntConst(0x3F3F3F3F3F3F3F3F, 64));
    auto s2 = createOr(s1, t2m);
    auto t3 = createRawLShr(s2, getUnsignedIntConst(4, 64));
    auto t3m = createAnd(t3, getUnsignedIntConst(0x0F0F0F0F0F0F0F0F, 64));
    auto s3 = createOr(s2, t3m);

    // extract LSB
    auto bits = createAnd(s3, getUnsignedIntConst(0x0101010101010101, 64));

    // scale any 0x01 to 0xFF
    auto res = createMul(bits, getUnsignedIntConst(0xFF, 64));
    updateOutputReg(res);
    break;
  }

  case RISCV::REV8_RV64:
  case RISCV::SEXT_B:
  case RISCV::SEXT_H:
  case RISCV::ZEXT_H_RV64: {
    auto a = readFromRegOperand(1, i64ty);

    Value *res{nullptr};
    switch (opcode) {
    case RISCV::REV8_RV64:
      res = createBSwap(a);
      break;
    case RISCV::SEXT_B:
      res = createTrunc(a, i8ty);
      break;
    case RISCV::SEXT_H:
      res = createTrunc(a, i16ty);
      break;
    case RISCV::ZEXT_H_RV64:
      res = createZExt(createTrunc(a, i16ty), i64ty);
      break;
    default:
      assert(false);
    }
    updateOutputReg(res, /*SExt=*/true);
    break;
  }

  case RISCV::MIN:
  case RISCV::MINU:
  case RISCV::MAX:
  case RISCV::MAXU: {
    auto a = readFromRegOperand(1, i64ty);
    auto b = readFromRegOperand(2, i64ty);
    Value *res{nullptr};
    switch (opcode) {
    case RISCV::MIN:
      res = createSMin(a, b);
      break;
    case RISCV::MINU:
      res = createUMin(a, b);
      break;
    case RISCV::MAX:
      res = createSMax(a, b);
      break;
    case RISCV::MAXU:
      res = createUMax(a, b);
      break;
    default:
      assert(false);
    }
    updateOutputReg(res);
    break;
  }

  case RISCV::ANDN:
  case RISCV::ORN: {
    auto a = readFromRegOperand(1, i64ty);
    auto b = readFromRegOperand(2, i64ty);
    auto notb = createNot(b);

    Value *res{nullptr};
    switch (opcode) {
    case RISCV::ANDN:
      res = createAnd(a, notb);
      break;
    case RISCV::ORN:
      res = createOr(a, notb);
      break;
    default:
      assert(false);
    }
    updateOutputReg(res);
    break;
  }

  case RISCV::XNOR: {
    auto a = readFromRegOperand(1, i64ty);
    auto b = readFromRegOperand(2, i64ty);
    auto res = createNot(createXor(a, b));
    updateOutputReg(res);
    break;
  }

  case RISCV::SH1ADD:
  case RISCV::SH1ADD_UW:
  case RISCV::SH2ADD:
  case RISCV::SH2ADD_UW:
  case RISCV::SH3ADD:
  case RISCV::SH3ADD_UW: {
    auto a = readFromRegOperand(1, i64ty);
    auto b = readFromRegOperand(2, i64ty);

    uint64_t shamt = 0;
    switch (opcode) {
    case RISCV::SH1ADD:
    case RISCV::SH1ADD_UW:
      shamt = 1;
      break;
    case RISCV::SH2ADD:
    case RISCV::SH2ADD_UW:
      shamt = 2;
      break;
    case RISCV::SH3ADD:
    case RISCV::SH3ADD_UW:
      shamt = 3;
      break;
    default:
      assert(false);
    }
    assert(shamt != 0);
    auto shamt_val = getUnsignedIntConst(shamt, 64);

    Value *index{nullptr};
    switch (opcode) {
    case RISCV::SH1ADD:
    case RISCV::SH2ADD:
    case RISCV::SH3ADD:
      index = a;
      break;
    case RISCV::SH1ADD_UW:
    case RISCV::SH2ADD_UW:
    case RISCV::SH3ADD_UW:
      index = createZExt(createTrunc(a, i32ty), i64ty);
      break;
    default:
      assert(false);
    }
    assert(index);

    auto a_sh1 = createMaskedShl(index, shamt_val);
    auto res = createAdd(a_sh1, b);
    updateOutputReg(res);
    break;
  }

  /*
   * Floating point instructions (F, D, Q, and Zfh extensions)
   */

#define CASE_FP_OPCODES(OPCODE)                                                \
  case RISCV::OPCODE##_H:                                                      \
  case RISCV::OPCODE##_S:                                                      \
  case RISCV::OPCODE##_D:                                                      \
  case RISCV::OPCODE##_Q

    CASE_FP_OPCODES(FLI) : {
      auto operandTy = getFPType(getRegSize(CurInst->getOperand(0).getReg()));
      auto imm = CurInst->getOperand(1).getImm();
      updateOutputReg(
          ConstantFP::get(Ctx, getFLIValue(imm, operandTy->getFltSemantics())));
      break;
    }

  case RISCV::FCVT_H_W:
  case RISCV::FCVT_S_W:
  case RISCV::FCVT_D_W:
  case RISCV::FCVT_Q_W: {
    auto operandSize = getRegSize(CurInst->getOperand(0).getReg());
    auto operandTy = getFPType(operandSize);
    auto a = readFromRegOperand(1, i64ty);
    auto a32 = createTrunc(a, i32ty);
    auto f = liftRoundedFP(Intrinsic::experimental_constrained_sitofp,
                           operandTy, {a32}, CurInst->getOperand(2).getImm());
    updateOutputReg(f);
    break;
  }

  case RISCV::FCVT_H_L:
  case RISCV::FCVT_S_L:
  case RISCV::FCVT_D_L:
  case RISCV::FCVT_Q_L: {
    auto operandSize = getRegSize(CurInst->getOperand(0).getReg());
    auto operandTy = getFPType(operandSize);
    auto a = readFromRegOperand(1, i64ty);
    auto f = liftRoundedFP(Intrinsic::experimental_constrained_sitofp,
                           operandTy, {a}, CurInst->getOperand(2).getImm());
    updateOutputReg(f);
    break;
  }

  case RISCV::FCVT_H_WU:
  case RISCV::FCVT_S_WU:
  case RISCV::FCVT_D_WU:
  case RISCV::FCVT_Q_WU: {
    auto operandSize = getRegSize(CurInst->getOperand(0).getReg());
    auto operandTy = getFPType(operandSize);
    auto a = readFromRegOperand(1, i64ty);
    auto a32 = createTrunc(a, i32ty);
    auto f = liftRoundedFP(Intrinsic::experimental_constrained_uitofp,
                           operandTy, {a32}, CurInst->getOperand(2).getImm());
    updateOutputReg(f);
    break;
  }

  case RISCV::FCVT_H_LU:
  case RISCV::FCVT_S_LU:
  case RISCV::FCVT_D_LU:
  case RISCV::FCVT_Q_LU: {
    auto operandSize = getRegSize(CurInst->getOperand(0).getReg());
    auto operandTy = getFPType(operandSize);
    auto a = readFromRegOperand(1, i64ty);
    auto f = liftRoundedFP(Intrinsic::experimental_constrained_uitofp,
                           operandTy, {a}, CurInst->getOperand(2).getImm());
    updateOutputReg(f);
    break;
  }

    CASE_FP_OPCODES(FCVT_W) : {
      auto operandSize = getRegSize(CurInst->getOperand(1).getReg());
      auto operandTy = getFPType(operandSize);
      auto f = readFromFPRegOperand(1, operandTy);
      auto f_round = liftRoundingToInt(f, CurInst->getOperand(2).getImm());
      Value *a = createFPToSI_sat(f_round, i32ty);
      // RISC-V maps NaNs to the maximum integer, whereas LLVM maps them to 0.
      a = createSelect(createIsFPClass(f, fcNan), getSignedMaxConst(32), a);
      updateOutputReg(a, true);
      break;
    }

    CASE_FP_OPCODES(FCVT_WU) : {
      auto operandSize = getRegSize(CurInst->getOperand(1).getReg());
      auto operandTy = getFPType(operandSize);
      auto f = readFromFPRegOperand(1, operandTy);
      auto f_round = liftRoundingToInt(f, CurInst->getOperand(2).getImm());
      Value *a = createFPToUI_sat(f_round, i32ty);
      a = createSelect(createIsFPClass(f, fcNan), getAllOnesConst(32), a);
      updateOutputReg(a, true);
      break;
    }

    CASE_FP_OPCODES(FCVT_L) : {
      auto operandSize = getRegSize(CurInst->getOperand(1).getReg());
      auto operandTy = getFPType(operandSize);
      auto f = readFromFPRegOperand(1, operandTy);
      auto f_round = liftRoundingToInt(f, CurInst->getOperand(2).getImm());
      Value *a = createFPToSI_sat(f_round, i64ty);
      a = createSelect(createIsFPClass(f, fcNan), getSignedMaxConst(64), a);
      updateOutputReg(a);
      break;
    }

    CASE_FP_OPCODES(FCVT_LU) : {
      auto operandSize = getRegSize(CurInst->getOperand(1).getReg());
      auto operandTy = getFPType(operandSize);
      auto f = readFromFPRegOperand(1, operandTy);
      auto f_round = liftRoundingToInt(f, CurInst->getOperand(2).getImm());
      Value *a = createFPToUI_sat(f_round, i64ty);
      a = createSelect(createIsFPClass(f, fcNan), getAllOnesConst(64), a);
      updateOutputReg(a);
      break;
    }

  case RISCV::FCVTMOD_W_D: {
    assert(CurInst->getOperand(2).getImm() == RISCVFPRndMode::RTZ);
    auto src = readFromFPRegOperand(1, getFPType(64));
    auto bits = createBitCast(src, i64ty);
    auto exponent = createAnd(createRawLShr(bits, getUnsignedIntConst(52, 64)),
                              getUnsignedIntConst(0x7ff, 64));
    auto significand =
        createOr(createAnd(bits, getUnsignedIntConst((1ULL << 52) - 1, 64)),
                 getUnsignedIntConst(1ULL << 52, 64));

    // A normal double has magnitude significand * 2^(exponent - 1023 - 52).
    // Extract the low integer word directly; a saturating FP conversion would
    // lose these bits for large finite inputs. Mask the shifts so both arms of
    // the select are defined even for exponents outside the useful range.
    auto shiftBias = getUnsignedIntConst(1023 + 52, 64);
    auto right = createMaskedLShr(significand, createSub(shiftBias, exponent));
    auto left = createMaskedShl(significand, createSub(exponent, shiftBias));
    auto shiftRight = createICmp(ICmpInst::ICMP_ULT, exponent, shiftBias);
    auto magnitude = createTrunc(createSelect(shiftRight, right, left), i32ty);
    auto negative =
        createICmp(ICmpInst::ICMP_SLT, bits, getUnsignedIntConst(0, 64));
    auto zero = getUnsignedIntConst(0, 32);
    auto result = createSelect(negative, createSub(zero, magnitude), magnitude);

    // Values below 1 truncate to zero. At unbiased exponents >= 52+32, every
    // finite value is a multiple of 2^32. The upper range also includes
    // infinities and NaNs, for which FCVTMOD explicitly returns zero.
    auto atLeastOne =
        createICmp(ICmpInst::ICMP_UGE, exponent, getUnsignedIntConst(1023, 64));
    auto hasLowBits = createICmp(ICmpInst::ICMP_ULT, exponent,
                                 getUnsignedIntConst(1023 + 52 + 32, 64));
    result = createSelect(createAnd(atLeastOne, hasLowBits), result, zero);
    updateOutputReg(result, /*SExt=*/true);
    break;
  }

  case RISCV::FCVT_H_S:
  case RISCV::FCVT_H_D:
  case RISCV::FCVT_S_H:
  case RISCV::FCVT_S_D:
  case RISCV::FCVT_S_Q:
  case RISCV::FCVT_D_H:
  case RISCV::FCVT_D_S:
  case RISCV::FCVT_D_Q:
  case RISCV::FCVT_Q_S:
  case RISCV::FCVT_Q_D: {
    auto srcSize = getRegSize(CurInst->getOperand(1).getReg());
    auto srcTy = getFPType(srcSize);
    auto tgtSize = getRegSize(CurInst->getOperand(0).getReg());
    auto tgtTy = getFPType(tgtSize);
    auto src = readFromFPRegOperand(1, srcTy);
    auto tgt = srcSize > tgtSize
                   ? liftRoundedFP(Intrinsic::experimental_constrained_fptrunc,
                                    tgtTy, {src}, CurInst->getOperand(2).getImm())
                   : createFPExt(src, tgtTy);
    updateOutputReg(canonicalizeNaN(tgt));
    break;
  }

  case RISCV::FMV_H_X:
  case RISCV::FMV_W_X:
  case RISCV::FMV_D_X: {
    auto operandSize = getRegSize(CurInst->getOperand(0).getReg());
    auto operandTy = getFPType(operandSize);
    auto a = readFromRegOperand(1, i64ty);
    if (operandSize != 64)
      a = createTrunc(a, i64ty->getWithNewBitWidth(operandSize));
    auto f = createBitCast(a, operandTy);
    updateOutputReg(f);
    break;
  }

  case RISCV::FMV_X_H:
  case RISCV::FMV_X_W:
  case RISCV::FMV_X_D: {
    auto operandSize = getRegSize(CurInst->getOperand(1).getReg());
    auto operandTy = getFPType(operandSize);
    auto a = readFromFPRegOperand(1, operandTy, /*checkNaNBox=*/false);
    auto f = createBitCast(
        a, IntegerType::getIntNTy(a->getContext(),
                                  a->getType()->getScalarSizeInBits()));
    // Upper bits are filled with the fp number's sign bit.
    updateOutputReg(f, true);
    break;
  }

    // Zfa round-to-integer. Rounds rs1 to an integral value using the
    // rounding mode in the rm field, returning the result in the same FP
    // format. Zeroes and infinities are returned unmodified, which is also
    // what the LLVM rounding intrinsics do. FROUNDNX additionally raises the
    // inexact flag; since we don't model fflags, it lifts identically.
    CASE_FP_OPCODES(FROUND) :
    CASE_FP_OPCODES(FROUNDNX) : {
      auto operandSize = getRegSize(CurInst->getOperand(0).getReg());
      auto a = readFromFPRegOperand(1, getFPType(operandSize));
      auto res = liftRoundingToInt(a, CurInst->getOperand(2).getImm());
      updateOutputReg(canonicalizeNaN(res));
      break;
    }

    CASE_FP_OPCODES(FSQRT) : {
      auto operandSize = getRegSize(CurInst->getOperand(0).getReg());
      auto a = readFromFPRegOperand(1, getFPType(operandSize));
      auto res = liftRoundedFP(Intrinsic::experimental_constrained_sqrt,
                               a->getType(), {a},
                               CurInst->getOperand(2).getImm());
      updateOutputReg(canonicalizeNaN(res));
      break;
    }

#define HANDLE_FP_BINARY_OP(OPCODE, INST, ROUNDING_ID)                         \
  CASE_FP_OPCODES(OPCODE) : {                                                  \
    auto operandSize = getRegSize(CurInst->getOperand(0).getReg());            \
    auto operandTy = getFPType(operandSize);                                   \
    auto a = readFromFPRegOperand(1, operandTy);                               \
    auto b = readFromFPRegOperand(2, operandTy);                               \
    Value *res;                                                               \
    if (Intrinsic::ROUNDING_ID != Intrinsic::not_intrinsic)                    \
      res = liftRoundedFP(Intrinsic::ROUNDING_ID, operandTy, {a, b},           \
                           CurInst->getOperand(3).getImm());                   \
    else                                                                      \
      res = create##INST(a, b);                                                \
    updateOutputReg(canonicalizeNaN(res));                                     \
    break;                                                                     \
  }

    HANDLE_FP_BINARY_OP(FADD, FAdd, experimental_constrained_fadd);
    HANDLE_FP_BINARY_OP(FSUB, FSub, experimental_constrained_fsub);
    HANDLE_FP_BINARY_OP(FMUL, FMul, experimental_constrained_fmul);
    HANDLE_FP_BINARY_OP(FDIV, FDiv, experimental_constrained_fdiv);
    HANDLE_FP_BINARY_OP(FMIN, MinimumNum, not_intrinsic);
    HANDLE_FP_BINARY_OP(FMAX, MaximumNum, not_intrinsic);

#undef HANDLE_FP_BINARY_OP

  case RISCV::FMINM_S:
  case RISCV::FMINM_D:
  case RISCV::FMAXM_S:
  case RISCV::FMAXM_D: {
    auto operandTy = getFPType(getRegSize(CurInst->getOperand(0).getReg()));
    auto a = readFromFPRegOperand(1, operandTy);
    auto b = readFromFPRegOperand(2, operandTy);
    // Zfa uses IEEE minimum/maximum: either NaN input produces a canonical NaN.
    auto id = opcode == RISCV::FMINM_S || opcode == RISCV::FMINM_D
                  ? Intrinsic::minimum
                  : Intrinsic::maximum;
    auto decl = Intrinsic::getOrInsertDeclaration(LiftedModule, id, operandTy);
    auto res = CallInst::Create(decl, {a, b}, nextName(), LLVMBB);
    updateOutputReg(canonicalizeNaN(res));
    break;
  }

    CASE_FP_OPCODES(FSGNJN) : {
      auto operandSize = getRegSize(CurInst->getOperand(0).getReg());
      auto operandTy = getFPType(operandSize);
      auto a = readFromFPRegOperand(1, operandTy);
      auto b = readFromFPRegOperand(2, operandTy);
      auto res = createCopySign(a, createFNeg(b));
      updateOutputReg(res);
      break;
    }

    CASE_FP_OPCODES(FSGNJX) : {
      auto operandSize = getRegSize(CurInst->getOperand(0).getReg());
      auto operandTy = getFPType(operandSize);
      auto a = readFromFPRegOperand(1, operandTy);
      auto b = readFromFPRegOperand(2, operandTy);
      auto bitsTy = getIntTy(operandSize);
      auto abits = createBitCast(a, bitsTy);
      auto bbits = createBitCast(b, bitsTy);
      auto amt = getUnsignedIntConst(operandSize - 1, operandSize);
      auto asign = createTrunc(createRawLShr(abits, amt), i1ty);
      auto bsign = createTrunc(createRawLShr(bbits, amt), i1ty);
      auto ressign = createXor(asign, bsign);
      auto resbit = createRawShl(createZExt(ressign, bitsTy), amt);
      auto one = getUnsignedIntConst(1, operandSize);
      auto nosign = createRawLShr(createRawShl(abits, one), one);
      auto res = createOr(nosign, resbit);
      updateOutputReg(createBitCast(res, operandTy));
      break;
    }

    CASE_FP_OPCODES(FSGNJ) : {
      auto operandSize = getRegSize(CurInst->getOperand(0).getReg());
      auto operandTy = getFPType(operandSize);
      auto a = readFromFPRegOperand(1, operandTy);
      auto b = readFromFPRegOperand(2, operandTy);
      auto res = createCopySign(a, b);
      updateOutputReg(res);
      break;
    }

#define HANDLE_FP_CMP_OP(OPCODE, INST)                                         \
  CASE_FP_OPCODES(OPCODE) : {                                                  \
    auto operandSize = getRegSize(CurInst->getOperand(1).getReg());            \
    auto operandTy = getFPType(operandSize);                                   \
    auto a = readFromFPRegOperand(1, operandTy);                               \
    auto b = readFromFPRegOperand(2, operandTy);                               \
    auto res = createFCmp(FCmpInst::FCMP_##INST, a, b);                        \
    updateOutputReg(createZExt(res, i64ty));                                   \
    break;                                                                     \
  }

    // Quiet comparisons differ only in exception flags, which we do not model.
  case RISCV::FLTQ_S:
  case RISCV::FLTQ_D:
    HANDLE_FP_CMP_OP(FLT, OLT);
  case RISCV::FLEQ_S:
  case RISCV::FLEQ_D:
    HANDLE_FP_CMP_OP(FLE, OLE);
    HANDLE_FP_CMP_OP(FEQ, OEQ);

#undef HANDLE_FP_CMP_OP

    CASE_FP_OPCODES(FMADD) : {
      auto operandSize = getRegSize(CurInst->getOperand(0).getReg());
      auto operandTy = getFPType(operandSize);
      auto a = readFromFPRegOperand(1, operandTy);
      auto b = readFromFPRegOperand(2, operandTy);
      auto c = readFromFPRegOperand(3, operandTy);
      auto res = liftRoundedFP(Intrinsic::experimental_constrained_fma,
                               operandTy, {a, b, c},
                               CurInst->getOperand(4).getImm());
      updateOutputReg(canonicalizeNaN(res));
      break;
    }

    CASE_FP_OPCODES(FMSUB) : {
      auto operandSize = getRegSize(CurInst->getOperand(0).getReg());
      auto operandTy = getFPType(operandSize);
      auto a = readFromFPRegOperand(1, operandTy);
      auto b = readFromFPRegOperand(2, operandTy);
      auto c = readFromFPRegOperand(3, operandTy);
      auto res = liftRoundedFP(Intrinsic::experimental_constrained_fma,
                               operandTy, {a, b, createFNeg(c)},
                               CurInst->getOperand(4).getImm());
      updateOutputReg(canonicalizeNaN(res));
      break;
    }

    CASE_FP_OPCODES(FNMADD) : {
      auto operandSize = getRegSize(CurInst->getOperand(0).getReg());
      auto operandTy = getFPType(operandSize);
      auto a = readFromFPRegOperand(1, operandTy);
      auto b = readFromFPRegOperand(2, operandTy);
      auto c = readFromFPRegOperand(3, operandTy);
      // Negate operands before the fused operation: negating the rounded sum
      // gives the wrong sign for exact zero and reverses directed rounding.
      auto res = liftRoundedFP(Intrinsic::experimental_constrained_fma,
                               operandTy, {createFNeg(a), b, createFNeg(c)},
                               CurInst->getOperand(4).getImm());
      updateOutputReg(canonicalizeNaN(res));
      break;
    }

    CASE_FP_OPCODES(FNMSUB) : {
      auto operandSize = getRegSize(CurInst->getOperand(0).getReg());
      auto operandTy = getFPType(operandSize);
      auto a = readFromFPRegOperand(1, operandTy);
      auto b = readFromFPRegOperand(2, operandTy);
      auto c = readFromFPRegOperand(3, operandTy);
      auto res = liftRoundedFP(Intrinsic::experimental_constrained_fma,
                               operandTy, {createFNeg(a), b, c},
                               CurInst->getOperand(4).getImm());
      updateOutputReg(canonicalizeNaN(res));
      break;
    }

    CASE_FP_OPCODES(FCLASS) : {
      auto operandSize = getRegSize(CurInst->getOperand(1).getReg());
      auto operandTy = getFPType(operandSize);
      auto a = readFromFPRegOperand(1, operandTy);
      Value *res = ConstantInt::get(i64ty, 1); // fcNegInf -> 1 << 0
      auto createIte = [&](FPClassTest test, uint32_t Bit) {
        res = createSelect(createIsFPClass(a, test),
                           ConstantInt::get(i64ty, 1ULL << Bit), res);
      };
      createIte(fcNegNormal, 1);
      createIte(fcNegSubnormal, 2);
      createIte(fcNegZero, 3);
      createIte(fcPosZero, 4);
      createIte(fcPosSubnormal, 5);
      createIte(fcPosNormal, 6);
      createIte(fcPosInf, 7);
      createIte(fcSNan, 8);
      createIte(fcQNan, 9);
      updateOutputReg(res);
      break;
    }

#undef CASE_FP_OPCODES

  case RISCV::FLH:
  case RISCV::FLW:
  case RISCV::FLD:
  case RISCV::FLQ: {
    auto operandSize = getRegSize(CurInst->getOperand(0).getReg());
    auto operandTy = getFPType(operandSize);
    Value *ptr = getPointerOperand();
    Value *loaded = createLoad(operandTy, ptr);
    updateOutputReg(loaded);
    break;
  }

  case RISCV::FSH:
  case RISCV::FSW:
  case RISCV::FSD:
  case RISCV::FSQ: {
    auto operandSize = getRegSize(CurInst->getOperand(0).getReg());
    auto operandTy = getFPType(operandSize);
    auto value = readFromFPRegOperand(0, operandTy, /*checkNaNBox=*/false);
    auto ptr = getPointerOperand();
    createStore(value, ptr);
    break;
  }

  default:
    // vector instructions, and the vector CSR reads, are in
    // riscv2llvm_vector.cpp
    if (!liftVector(opcode))
      visitError();
  }
}
