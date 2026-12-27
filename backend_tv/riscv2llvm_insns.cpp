/*
 * the RISC-V instruction dispatcher. lift() maps each opcode to a lifting
 * helper; the helpers live in topic files:
 *
 * - riscv2llvm_int.cpp: base ISA, Zicond, M, B, and Zcmp
 * - riscv2llvm_float.cpp: F, D, Q, Zfh, and Zfa
 * - riscv2llvm_vector.cpp: V, plus the vector and fixed-point CSRs
 * - riscv2llvm_vector_fp.cpp: V floating point
 * - riscv2llvm_crypto.cpp: Zbkx and the scalar and vector cryptography
 *   extensions
 */

#include "backend_tv/riscv2llvm.h"

#define GET_INSTRINFO_ENUM
#define GET_INSTRINFO_MC_HELPER_DECLS
#include "Target/RISCV/RISCVGenInstrInfo.inc"

#define GET_SUBTARGETINFO_ENUM
#include "Target/RISCV/RISCVGenSubtargetInfo.inc"

#define GET_REGINFO_ENUM
#include "Target/RISCV/RISCVGenRegisterInfo.inc"

using namespace std;
using namespace lifter;
using namespace llvm;

// Copied from MCTargetDesc/RISCVBaseInfo.h; needed by the generated
// uncompress code below
namespace llvm::RISCVOp {
bool isBareSymbolPlusConstant(const MCOperand &MO);
} // namespace llvm::RISCVOp

#define GEN_UNCOMPRESS_INSTR
#include "Target/RISCV/RISCVGenCompressInstEmitter.inc"

MCInst riscv2llvm::uncompressed(const MCInst &I) {
  MCInst res;
  if (uncompressInst(res, I, *STI))
    return res;
  return I;
}

void riscv2llvm::lift(MCInst &I) {
  MCInst uncompressedInst;
  if (uncompressInst(uncompressedInst, I, *STI)) {
    // Overwrite the original MCInst as CurInst is also used by helper
    // functions.
    I = uncompressedInst;
  }

  enterVTypeBlock();
  if (curVTypes.size() > 1 && dependsOnVType(I)) {
    liftForEachVType(I);
    return;
  }

  auto opcode = I.getOpcode();

  auto newbb = BasicBlock::Create(Ctx, "lifter_" + nextName(), liftedFn);
  if (!LLVMBB->hasTerminator())
    createBranch(newbb);
  LLVMBB = newbb;

  switch (opcode) {

    /*
     * Standard instructions
     */

  case RISCV::C_NOP_HINT:
    break;

  // Zicbop prefetches are hints: they never fault and have no
  // architecturally visible effect
  case RISCV::PREFETCH_I:
  case RISCV::PREFETCH_R:
  case RISCV::PREFETCH_W:
    break;

  // unimp is what llc emits for llvm.trap. ebreak (llvm.debugtrap, which is
  // rejected in the source, so only reached from inline or hand-written asm)
  // is treated the same way, like BRK on AArch64. Every instruction is
  // lifted into its own block, so code after the trap is simply unreachable
  case RISCV::UNIMP:
  case RISCV::C_UNIMP:
  case RISCV::EBREAK:
  case RISCV::C_EBREAK:
    createTrap();
    createUnreachable();
    break;

  case RISCV::JAL:
  case RISCV::C_J:
    liftJump(opcode);
    break;

  case RISCV::PseudoCALL:
    doDirectCall();
    break;

  case RISCV::PseudoTAIL:
    liftTail();
    break;

  case RISCV::JALR:
    liftJALR();
    break;

  case RISCV::BEQ:
    liftBranch(ICmpInst::ICMP_EQ);
    break;
  case RISCV::BNE:
    liftBranch(ICmpInst::ICMP_NE);
    break;
  case RISCV::BLT:
    liftBranch(ICmpInst::ICMP_SLT);
    break;
  case RISCV::BLTU:
    liftBranch(ICmpInst::ICMP_ULT);
    break;
  case RISCV::BGE:
    liftBranch(ICmpInst::ICMP_SGE);
    break;
  case RISCV::BGEU:
    liftBranch(ICmpInst::ICMP_UGE);
    break;

  case RISCV::C_ADD:
  case RISCV::ADD:
  case RISCV::SUB:
  case RISCV::AND:
  case RISCV::OR:
  case RISCV::XOR:
  case RISCV::SRL:
  case RISCV::SRA:
  case RISCV::SLL:
    liftIntBinary(opcode);
    break;

  case RISCV::ADDW:
  case RISCV::SUBW:
  case RISCV::SRLW:
  case RISCV::SLLW:
  case RISCV::SRAW:
    liftIntBinaryW(opcode);
    break;

  case RISCV::LUI:
    liftLUI();
    break;

  case RISCV::AUIPC:
    liftAUIPC();
    break;

  case RISCV::LB:
    liftLoad(8, /*sExt=*/true);
    break;
  case RISCV::LBU:
    liftLoad(8, /*sExt=*/false);
    break;
  case RISCV::LH:
    liftLoad(16, /*sExt=*/true);
    break;
  case RISCV::LHU:
    liftLoad(16, /*sExt=*/false);
    break;
  case RISCV::LW:
    liftLoad(32, /*sExt=*/true);
    break;
  case RISCV::LWU:
    liftLoad(32, /*sExt=*/false);
    break;
  case RISCV::LD:
    liftLoad(64, /*sExt=*/true);
    break;

  case RISCV::SB:
    liftStore(8);
    break;
  case RISCV::SH:
    liftStore(16);
    break;
  case RISCV::SW:
    liftStore(32);
    break;
  case RISCV::SD:
    liftStore(64);
    break;

  case RISCV::ADDI:
    liftADDI();
    break;

  case RISCV::SRAI:
  case RISCV::SRLI:
  case RISCV::SLLI:
  case RISCV::ANDI:
  case RISCV::XORI:
  case RISCV::ORI:
    liftIntBinaryImm(opcode);
    break;

  case RISCV::ADDIW:
    liftADDIW();
    break;

  case RISCV::SLLIW:
  case RISCV::SRAIW:
  case RISCV::SRLIW:
    liftShiftImmW(opcode);
    break;

  case RISCV::SLT:
    liftSetLessThan(ICmpInst::ICMP_SLT, /*isImm=*/false);
    break;
  case RISCV::SLTU:
    liftSetLessThan(ICmpInst::ICMP_ULT, /*isImm=*/false);
    break;
  case RISCV::SLTI:
    liftSetLessThan(ICmpInst::ICMP_SLT, /*isImm=*/true);
    break;
  case RISCV::SLTIU:
    liftSetLessThan(ICmpInst::ICMP_ULT, /*isImm=*/true);
    break;

    /*
     * Zicond extension instructions
     */

  case RISCV::CZERO_EQZ:
    liftCZero(/*ifZero=*/true);
    break;
  case RISCV::CZERO_NEZ:
    liftCZero(/*ifZero=*/false);
    break;

    /*
     * M extension instructions
     */

  case RISCV::MULH:
  case RISCV::MULHSU:
  case RISCV::MULHU:
    liftMulH(opcode);
    break;

  case RISCV::MUL:
  case RISCV::MULW:
    liftMul(opcode);
    break;

  case RISCV::DIV:
  case RISCV::DIVU:
  case RISCV::DIVW:
  case RISCV::DIVUW:
  case RISCV::REM:
  case RISCV::REMU:
  case RISCV::REMW:
  case RISCV::REMUW:
    liftDivRem(opcode);
    break;

    /*
     * B extension instructions
     */

  case RISCV::ADD_UW:
    liftAddUW();
    break;

  case RISCV::CLZ:
  case RISCV::CLZW:
  case RISCV::CPOP:
  case RISCV::CPOPW:
  case RISCV::CTZ:
  case RISCV::CTZW:
    liftBitCount(opcode);
    break;

  case RISCV::BSET:
  case RISCV::ROL:
  case RISCV::ROLW:
  case RISCV::ROR:
  case RISCV::RORW:
  case RISCV::BCLR:
  case RISCV::BEXT:
  case RISCV::BINV:
    liftBitManip(opcode);
    break;

  case RISCV::BSETI:
  case RISCV::RORI:
  case RISCV::RORIW:
  case RISCV::BCLRI:
  case RISCV::BEXTI:
  case RISCV::BINVI:
  case RISCV::SLLI_UW:
    liftBitManipImm(opcode);
    break;

  case RISCV::ORC_B:
    liftOrcB();
    break;

  case RISCV::REV8_RV64:
  case RISCV::BREV8:
  case RISCV::SEXT_B:
  case RISCV::SEXT_H:
  case RISCV::ZEXT_H_RV64:
    liftIntUnary(opcode);
    break;

  case RISCV::PACK:
  case RISCV::PACKH:
  case RISCV::PACKW:
    liftPack(opcode);
    break;

  case RISCV::CLMUL:
  case RISCV::CLMULH:
  case RISCV::CLMULR:
    liftClmul(opcode);
    break;

    /*
     * Zcmp
     */

  case RISCV::CM_PUSH:
  case RISCV::CM_POP:
  case RISCV::CM_POPRET:
  case RISCV::CM_POPRETZ:
    liftZcmpPushPop(opcode);
    break;

  case RISCV::CM_MVSA01:
  case RISCV::CM_MVA01S:
    liftZcmpMove(opcode);
    break;

    /*
     * Zbkx and scalar cryptography (riscv2llvm_crypto.cpp)
     */

  case RISCV::XPERM4:
  case RISCV::XPERM8:
    liftXperm(opcode);
    break;

  case RISCV::AES64ES:
  case RISCV::AES64ESM:
  case RISCV::AES64DS:
  case RISCV::AES64DSM:
    liftAES64Round(opcode);
    break;

  case RISCV::AES64IM:
    liftAES64IM();
    break;

  case RISCV::AES64KS1I:
    liftAES64KS1I();
    break;

  case RISCV::AES64KS2:
    liftAES64KS2();
    break;

  case RISCV::SHA256SIG0:
  case RISCV::SHA256SIG1:
  case RISCV::SHA256SUM0:
  case RISCV::SHA256SUM1:
  case RISCV::SHA512SIG0:
  case RISCV::SHA512SIG1:
  case RISCV::SHA512SUM0:
  case RISCV::SHA512SUM1:
  case RISCV::SM3P0:
  case RISCV::SM3P1:
    liftCryptoSigma(opcode);
    break;

  case RISCV::SM4ED:
  case RISCV::SM4KS:
    liftSM4(opcode);
    break;

    /*
     * Zvbc is with the other vector integer instructions; the vector
     * cryptography extensions are in riscv2llvm_crypto.cpp
     */

  case RISCV::VAESEF_VV:
  case RISCV::VAESEF_VS:
  case RISCV::VAESEM_VV:
  case RISCV::VAESEM_VS:
  case RISCV::VAESDF_VV:
  case RISCV::VAESDF_VS:
  case RISCV::VAESDM_VV:
  case RISCV::VAESDM_VS:
  case RISCV::VAESZ_VS:
    liftVAES(opcode);
    break;

  case RISCV::VAESKF1_VI:
  case RISCV::VAESKF2_VI:
    liftVAESKF(opcode);
    break;

  case RISCV::VGHSH_VV:
  case RISCV::VGMUL_VV:
    liftVGCM(opcode);
    break;

  case RISCV::VSHA2CH_VV:
  case RISCV::VSHA2CL_VV:
  case RISCV::VSHA2MS_VV:
    liftVSHA2(opcode);
    break;

  case RISCV::VSM4K_VI:
  case RISCV::VSM4R_VV:
  case RISCV::VSM4R_VS:
    liftVSM4(opcode);
    break;

  case RISCV::VSM3ME_VV:
  case RISCV::VSM3C_VI:
    liftVSM3(opcode);
    break;

  case RISCV::MIN:
  case RISCV::MINU:
  case RISCV::MAX:
  case RISCV::MAXU:
    liftMinMax(opcode);
    break;

  case RISCV::ANDN:
  case RISCV::ORN:
  case RISCV::XNOR:
    liftLogicNot(opcode);
    break;

  case RISCV::SH1ADD:
    liftShAdd(1, /*isUW=*/false);
    break;
  case RISCV::SH2ADD:
    liftShAdd(2, /*isUW=*/false);
    break;
  case RISCV::SH3ADD:
    liftShAdd(3, /*isUW=*/false);
    break;
  case RISCV::SH1ADD_UW:
    liftShAdd(1, /*isUW=*/true);
    break;
  case RISCV::SH2ADD_UW:
    liftShAdd(2, /*isUW=*/true);
    break;
  case RISCV::SH3ADD_UW:
    liftShAdd(3, /*isUW=*/true);
    break;

    /*
     * Floating point instructions (F, D, Q, and Zfh extensions)
     */

#define CASE_FP_OPCODES(OPCODE)                                                \
  case RISCV::OPCODE##_H:                                                      \
  case RISCV::OPCODE##_S:                                                      \
  case RISCV::OPCODE##_D:                                                      \
  case RISCV::OPCODE##_Q

    CASE_FP_OPCODES(FLI) : liftFLI();
    break;

  case RISCV::FCVT_H_W:
  case RISCV::FCVT_S_W:
  case RISCV::FCVT_D_W:
  case RISCV::FCVT_Q_W:
    liftFCvtFromInt(32, /*isSigned=*/true);
    break;
  case RISCV::FCVT_H_WU:
  case RISCV::FCVT_S_WU:
  case RISCV::FCVT_D_WU:
  case RISCV::FCVT_Q_WU:
    liftFCvtFromInt(32, /*isSigned=*/false);
    break;
  case RISCV::FCVT_H_L:
  case RISCV::FCVT_S_L:
  case RISCV::FCVT_D_L:
  case RISCV::FCVT_Q_L:
    liftFCvtFromInt(64, /*isSigned=*/true);
    break;
  case RISCV::FCVT_H_LU:
  case RISCV::FCVT_S_LU:
  case RISCV::FCVT_D_LU:
  case RISCV::FCVT_Q_LU:
    liftFCvtFromInt(64, /*isSigned=*/false);
    break;

    CASE_FP_OPCODES(FCVT_W) : liftFCvtToInt(32, /*isSigned=*/true);
    break;
    CASE_FP_OPCODES(FCVT_WU) : liftFCvtToInt(32, /*isSigned=*/false);
    break;
    CASE_FP_OPCODES(FCVT_L) : liftFCvtToInt(64, /*isSigned=*/true);
    break;
    CASE_FP_OPCODES(FCVT_LU) : liftFCvtToInt(64, /*isSigned=*/false);
    break;

  case RISCV::FCVTMOD_W_D:
    liftFCvtModWD();
    break;

  case RISCV::FCVT_H_S:
  case RISCV::FCVT_H_D:
  case RISCV::FCVT_S_H:
  case RISCV::FCVT_S_D:
  case RISCV::FCVT_S_Q:
  case RISCV::FCVT_D_H:
  case RISCV::FCVT_D_S:
  case RISCV::FCVT_D_Q:
  case RISCV::FCVT_Q_S:
  case RISCV::FCVT_Q_D:
    liftFCvtFP();
    break;

  // Zfbfmin
  case RISCV::FCVT_BF16_S:
    liftFCvtFP(FPFormat::IEEE, FPFormat::BFloat);
    break;
  case RISCV::FCVT_S_BF16:
    liftFCvtFP(FPFormat::BFloat, FPFormat::IEEE);
    break;

  case RISCV::FMV_H_X:
  case RISCV::FMV_W_X:
  case RISCV::FMV_D_X:
    liftFMvToFP();
    break;

  case RISCV::FMV_X_H:
  case RISCV::FMV_X_W:
  case RISCV::FMV_X_D:
    liftFMvFromFP();
    break;

    CASE_FP_OPCODES(FROUND) : CASE_FP_OPCODES(FROUNDNX) : liftFRound();
    break;

    CASE_FP_OPCODES(FSQRT) : liftFSqrt();
    break;

    CASE_FP_OPCODES(FADD)
        : liftFPBinary(Intrinsic::experimental_constrained_fadd);
    break;
    CASE_FP_OPCODES(FSUB)
        : liftFPBinary(Intrinsic::experimental_constrained_fsub);
    break;
    CASE_FP_OPCODES(FMUL)
        : liftFPBinary(Intrinsic::experimental_constrained_fmul);
    break;
    CASE_FP_OPCODES(FDIV)
        : liftFPBinary(Intrinsic::experimental_constrained_fdiv);
    break;

    CASE_FP_OPCODES(FMIN) : liftFMinMax(Intrinsic::minimumnum);
    break;
    CASE_FP_OPCODES(FMAX) : liftFMinMax(Intrinsic::maximumnum);
    break;
  case RISCV::FMINM_H:
  case RISCV::FMINM_S:
  case RISCV::FMINM_D:
    liftFMinMax(Intrinsic::minimum);
    break;
  case RISCV::FMAXM_H:
  case RISCV::FMAXM_S:
  case RISCV::FMAXM_D:
    liftFMinMax(Intrinsic::maximum);
    break;

    CASE_FP_OPCODES(FSGNJ) : liftFSgnj(/*negate=*/false);
    break;
    CASE_FP_OPCODES(FSGNJN) : liftFSgnj(/*negate=*/true);
    break;
    CASE_FP_OPCODES(FSGNJX) : liftFSgnjx();
    break;

    // Quiet comparisons differ only in exception flags, which we do not model.
  case RISCV::FLTQ_H:
  case RISCV::FLTQ_S:
  case RISCV::FLTQ_D:
    CASE_FP_OPCODES(FLT) : liftFCompare(FCmpInst::FCMP_OLT);
    break;
  case RISCV::FLEQ_H:
  case RISCV::FLEQ_S:
  case RISCV::FLEQ_D:
    CASE_FP_OPCODES(FLE) : liftFCompare(FCmpInst::FCMP_OLE);
    break;
    CASE_FP_OPCODES(FEQ) : liftFCompare(FCmpInst::FCMP_OEQ);
    break;

    CASE_FP_OPCODES(FMADD)
        : liftFMulAdd(/*negProduct=*/false,
                      /*negAddend=*/false);
    break;
    CASE_FP_OPCODES(FMSUB)
        : liftFMulAdd(/*negProduct=*/false,
                      /*negAddend=*/true);
    break;
    CASE_FP_OPCODES(FNMADD)
        : liftFMulAdd(/*negProduct=*/true,
                      /*negAddend=*/true);
    break;
    CASE_FP_OPCODES(FNMSUB)
        : liftFMulAdd(/*negProduct=*/true,
                      /*negAddend=*/false);
    break;

    CASE_FP_OPCODES(FCLASS) : liftFClass();
    break;

#undef CASE_FP_OPCODES

  case RISCV::FLH:
  case RISCV::FLW:
  case RISCV::FLD:
  case RISCV::FLQ:
    liftFLoad();
    break;

  case RISCV::FSH:
  case RISCV::FSW:
  case RISCV::FSD:
  case RISCV::FSQ:
    liftFStore();
    break;

    /*
     * Vector configuration and CSRs
     */

  case RISCV::VSETVLI:
  case RISCV::VSETIVLI:
  case RISCV::VSETVL:
    liftVSet(opcode);
    break;

  // any access to the fixed-point CSRs
  case RISCV::CSRRW:
  case RISCV::CSRRC:
  case RISCV::CSRRWI:
  case RISCV::CSRRSI:
  case RISCV::CSRRCI:
    if (!liftVFixedPointCSR(opcode))
      visitError();
    break;

  // csrr rd, csr on the read-only vector CSRs, or any csrrs on the
  // fixed-point ones
  case RISCV::CSRRS:
    if (!liftVCSRRS())
      visitError();
    break;

    /*
     * Vector integer instructions
     */

  case RISCV::VMV_V_I:
  case RISCV::VMV_V_X:
  case RISCV::VMV_V_V:
    liftVMvV(opcode);
    break;

#define VINT_VV(NAME, OP)                                                      \
  case RISCV::NAME##_VV:                                                       \
    liftVIntBinary(VIntOp::OP);                                                \
    break;
#define VINT_VX(NAME, OP)                                                      \
  case RISCV::NAME##_VX:                                                       \
    liftVIntBinary(VIntOp::OP);                                                \
    break;
#define VINT_VI(NAME, OP)                                                      \
  case RISCV::NAME##_VI:                                                       \
    liftVIntBinary(VIntOp::OP);                                                \
    break;
#define VINT_VV_VX(NAME, OP) VINT_VV(NAME, OP) VINT_VX(NAME, OP)
#define VINT_VV_VX_VI(NAME, OP) VINT_VV_VX(NAME, OP) VINT_VI(NAME, OP)
    VINT_VV_VX_VI(VADD, Add)
    VINT_VV_VX(VSUB, Sub)
    VINT_VX(VRSUB, RSub)
    VINT_VI(VRSUB, RSub)
    VINT_VV_VX_VI(VAND, And)
    VINT_VV_VX_VI(VOR, Or)
    VINT_VV_VX_VI(VXOR, Xor)
    VINT_VV_VX_VI(VSLL, Sll)
    VINT_VV_VX_VI(VSRL, Srl)
    VINT_VV_VX_VI(VSRA, Sra)
    VINT_VV_VX(VMINU, MinU)
    VINT_VV_VX(VMIN, Min)
    VINT_VV_VX(VMAXU, MaxU)
    VINT_VV_VX(VMAX, Max)
    VINT_VV_VX(VMUL, Mul)
    VINT_VV_VX(VMULH, MulH)
    VINT_VV_VX(VMULHU, MulHU)
    VINT_VV_VX(VMULHSU, MulHSU)
    VINT_VV_VX(VDIVU, DivU)
    VINT_VV_VX(VDIV, Div)
    VINT_VV_VX(VREMU, RemU)
    VINT_VV_VX(VREM, Rem)
    VINT_VV_VX(VANDN, AndN)
    VINT_VV_VX(VCLMUL, ClMul)
    VINT_VV_VX(VCLMULH, ClMulH)
    VINT_VV_VX(VROL, Rol)
    VINT_VV_VX_VI(VROR, Ror)
    VINT_VV_VX_VI(VSADDU, SAddU)
    VINT_VV_VX_VI(VSADD, SAdd)
    VINT_VV_VX(VSSUBU, SSubU)
    VINT_VV_VX(VSSUB, SSub)
#undef VINT_VV_VX_VI
#undef VINT_VV_VX
#undef VINT_VI
#undef VINT_VX
#undef VINT_VV

#define VCMP(NAME, PRED)                                                       \
  case RISCV::NAME:                                                            \
    liftVIntCompare(ICmpInst::PRED);                                           \
    break;
    VCMP(VMSEQ_VV, ICMP_EQ)
    VCMP(VMSEQ_VX, ICMP_EQ)
    VCMP(VMSEQ_VI, ICMP_EQ)
    VCMP(VMSNE_VV, ICMP_NE)
    VCMP(VMSNE_VX, ICMP_NE)
    VCMP(VMSNE_VI, ICMP_NE)
    VCMP(VMSLTU_VV, ICMP_ULT)
    VCMP(VMSLTU_VX, ICMP_ULT)
    VCMP(VMSLT_VV, ICMP_SLT)
    VCMP(VMSLT_VX, ICMP_SLT)
    VCMP(VMSLEU_VV, ICMP_ULE)
    VCMP(VMSLEU_VX, ICMP_ULE)
    VCMP(VMSLEU_VI, ICMP_ULE)
    VCMP(VMSLE_VV, ICMP_SLE)
    VCMP(VMSLE_VX, ICMP_SLE)
    VCMP(VMSLE_VI, ICMP_SLE)
    VCMP(VMSGTU_VX, ICMP_UGT)
    VCMP(VMSGTU_VI, ICMP_UGT)
    VCMP(VMSGT_VX, ICMP_SGT)
    VCMP(VMSGT_VI, ICMP_SGT)
#undef VCMP

  case RISCV::VMERGE_VVM:
  case RISCV::VMERGE_VXM:
  case RISCV::VMERGE_VIM:
    liftVMerge();
    break;

  // averaging add and subtract
  case RISCV::VAADDU_VV:
  case RISCV::VAADDU_VX:
    liftVAveraging(/*isSub=*/false, /*isSigned=*/false);
    break;
  case RISCV::VAADD_VV:
  case RISCV::VAADD_VX:
    liftVAveraging(/*isSub=*/false, /*isSigned=*/true);
    break;
  case RISCV::VASUBU_VV:
  case RISCV::VASUBU_VX:
    liftVAveraging(/*isSub=*/true, /*isSigned=*/false);
    break;
  case RISCV::VASUB_VV:
  case RISCV::VASUB_VX:
    liftVAveraging(/*isSub=*/true, /*isSigned=*/true);
    break;

  // fractional multiply and scaling shifts
  case RISCV::VSMUL_VV:
  case RISCV::VSMUL_VX:
    liftVFracMul();
    break;
  case RISCV::VSSRL_VV:
  case RISCV::VSSRL_VX:
  case RISCV::VSSRL_VI:
    liftVScalingShift(/*isArith=*/false);
    break;
  case RISCV::VSSRA_VV:
  case RISCV::VSSRA_VX:
  case RISCV::VSSRA_VI:
    liftVScalingShift(/*isArith=*/true);
    break;

  // narrowing fixed-point clip
  case RISCV::VNCLIPU_WV:
  case RISCV::VNCLIPU_WX:
  case RISCV::VNCLIPU_WI:
    liftVNarrowClip(/*isSigned=*/false);
    break;
  case RISCV::VNCLIP_WV:
  case RISCV::VNCLIP_WX:
  case RISCV::VNCLIP_WI:
    liftVNarrowClip(/*isSigned=*/true);
    break;

#define VWIDE(NAME, OP, WIDEVS2)                                               \
  case RISCV::NAME:                                                            \
    liftVWidenBinary(VWideOp::OP, WIDEVS2);                                    \
    break;
    VWIDE(VWADDU_VV, AddU, false)
    VWIDE(VWADDU_VX, AddU, false)
    VWIDE(VWADD_VV, Add, false)
    VWIDE(VWADD_VX, Add, false)
    VWIDE(VWSUBU_VV, SubU, false)
    VWIDE(VWSUBU_VX, SubU, false)
    VWIDE(VWSUB_VV, Sub, false)
    VWIDE(VWSUB_VX, Sub, false)
    VWIDE(VWADDU_WV, AddU, true)
    VWIDE(VWADDU_WX, AddU, true)
    VWIDE(VWADD_WV, Add, true)
    VWIDE(VWADD_WX, Add, true)
    VWIDE(VWSUBU_WV, SubU, true)
    VWIDE(VWSUBU_WX, SubU, true)
    VWIDE(VWSUB_WV, Sub, true)
    VWIDE(VWSUB_WX, Sub, true)
    VWIDE(VWMULU_VV, MulU, false)
    VWIDE(VWMULU_VX, MulU, false)
    VWIDE(VWMUL_VV, Mul, false)
    VWIDE(VWMUL_VX, Mul, false)
    VWIDE(VWMULSU_VV, MulSU, false)
    VWIDE(VWMULSU_VX, MulSU, false)
    VWIDE(VWSLL_VV, Sll, false)
    VWIDE(VWSLL_VX, Sll, false)
    VWIDE(VWSLL_VI, Sll, false)
#undef VWIDE

#define VUNARY(NAME, OP)                                                       \
  case RISCV::NAME:                                                            \
    liftVIntUnary(VUnaryOp::OP);                                               \
    break;
    VUNARY(VBREV_V, Brev)
    VUNARY(VBREV8_V, Brev8)
    VUNARY(VREV8_V, Rev8)
    VUNARY(VCLZ_V, Clz)
    VUNARY(VCTZ_V, Ctz)
    VUNARY(VCPOP_V, Cpop)
#undef VUNARY

  case RISCV::VZEXT_VF2:
    liftVExtend(2, false);
    break;
  case RISCV::VZEXT_VF4:
    liftVExtend(4, false);
    break;
  case RISCV::VZEXT_VF8:
    liftVExtend(8, false);
    break;
  case RISCV::VSEXT_VF2:
    liftVExtend(2, true);
    break;
  case RISCV::VSEXT_VF4:
    liftVExtend(4, true);
    break;
  case RISCV::VSEXT_VF8:
    liftVExtend(8, true);
    break;

  case RISCV::VNSRL_WV:
  case RISCV::VNSRL_WX:
  case RISCV::VNSRL_WI:
    liftVNarrowShift(false);
    break;
  case RISCV::VNSRA_WV:
  case RISCV::VNSRA_WX:
  case RISCV::VNSRA_WI:
    liftVNarrowShift(true);
    break;

#define VMAC(NAME, OP)                                                         \
  case RISCV::NAME##_VV:                                                       \
  case RISCV::NAME##_VX:                                                       \
    liftVMulAdd(VMacOp::OP);                                                   \
    break;
    VMAC(VMACC, Macc)
    VMAC(VNMSAC, Nmsac)
    VMAC(VMADD, Madd)
    VMAC(VNMSUB, Nmsub)
#undef VMAC

  case RISCV::VWMACCU_VV:
  case RISCV::VWMACCU_VX:
    liftVWidenMulAdd(false, false);
    break;
  case RISCV::VWMACC_VV:
  case RISCV::VWMACC_VX:
    liftVWidenMulAdd(true, true);
    break;
  case RISCV::VWMACCSU_VV:
  case RISCV::VWMACCSU_VX:
    liftVWidenMulAdd(true, false);
    break;
  case RISCV::VWMACCUS_VX:
    liftVWidenMulAdd(false, true);
    break;

  case RISCV::VADC_VVM:
  case RISCV::VADC_VXM:
  case RISCV::VADC_VIM:
    liftVAdcSbc(false);
    break;
  case RISCV::VSBC_VVM:
  case RISCV::VSBC_VXM:
    liftVAdcSbc(true);
    break;
  case RISCV::VMADC_VVM:
  case RISCV::VMADC_VXM:
  case RISCV::VMADC_VIM:
    liftVMadcMsbc(false, true);
    break;
  case RISCV::VMADC_VV:
  case RISCV::VMADC_VX:
  case RISCV::VMADC_VI:
    liftVMadcMsbc(false, false);
    break;
  case RISCV::VMSBC_VVM:
  case RISCV::VMSBC_VXM:
    liftVMadcMsbc(true, true);
    break;
  case RISCV::VMSBC_VV:
  case RISCV::VMSBC_VX:
    liftVMadcMsbc(true, false);
    break;

    /*
     * Vector mask, permutation, and reduction instructions
     */

#define VMASKLOGIC(NAME, OP)                                                   \
  case RISCV::NAME##_MM:                                                       \
    liftVMaskLogical(VMaskLogicOp::OP);                                        \
    break;
    VMASKLOGIC(VMAND, And)
    VMASKLOGIC(VMNAND, Nand)
    VMASKLOGIC(VMANDN, AndN)
    VMASKLOGIC(VMXOR, Xor)
    VMASKLOGIC(VMOR, Or)
    VMASKLOGIC(VMNOR, Nor)
    VMASKLOGIC(VMORN, OrN)
    VMASKLOGIC(VMXNOR, Xnor)
#undef VMASKLOGIC

  case RISCV::VCPOP_M:
    liftVMaskScalar(false);
    break;
  case RISCV::VFIRST_M:
    liftVMaskScalar(true);
    break;
  case RISCV::VID_V:
    liftVId();
    break;
  case RISCV::VMSBF_M:
    liftVMaskSetFirst(VSetFirstOp::Before);
    break;
  case RISCV::VMSIF_M:
    liftVMaskSetFirst(VSetFirstOp::Including);
    break;
  case RISCV::VMSOF_M:
    liftVMaskSetFirst(VSetFirstOp::Only);
    break;
  case RISCV::VIOTA_M:
    liftVIota();
    break;
  case RISCV::VCOMPRESS_VM:
    liftVCompress();
    break;

  case RISCV::VMV_X_S:
    liftVMvXS();
    break;
  case RISCV::VMV_S_X:
    liftVMvSX();
    break;

  case RISCV::VSLIDEUP_VX:
  case RISCV::VSLIDEUP_VI:
    liftVSlide(true);
    break;
  case RISCV::VSLIDEDOWN_VX:
  case RISCV::VSLIDEDOWN_VI:
    liftVSlide(false);
    break;
  case RISCV::VSLIDE1UP_VX:
    liftVSlide1(true);
    break;
  case RISCV::VSLIDE1DOWN_VX:
    liftVSlide1(false);
    break;

  case RISCV::VRGATHER_VV:
  case RISCV::VRGATHER_VX:
  case RISCV::VRGATHER_VI:
    liftVRGather(false);
    break;
  case RISCV::VRGATHEREI16_VV:
    liftVRGather(true);
    break;

#define VRED(NAME, OP)                                                         \
  case RISCV::NAME##_VS:                                                       \
    liftVReduce(VRedOp::OP);                                                   \
    break;
    VRED(VREDSUM, Sum)
    VRED(VREDMAXU, MaxU)
    VRED(VREDMAX, Max)
    VRED(VREDMINU, MinU)
    VRED(VREDMIN, Min)
    VRED(VREDAND, And)
    VRED(VREDOR, Or)
    VRED(VREDXOR, Xor)
#undef VRED
  case RISCV::VWREDSUMU_VS:
    liftVWidenReduce(false);
    break;
  case RISCV::VWREDSUM_VS:
    liftVWidenReduce(true);
    break;

    /*
     * Vector loads, stores, and whole-register moves
     */

#define VMEM_EEW(E)                                                            \
  case RISCV::VLE##E##_V:                                                      \
    liftVMemAccess(VAddrMode::Unit, E, 1, false, false);                       \
    break;                                                                     \
  case RISCV::VSE##E##_V:                                                      \
    liftVMemAccess(VAddrMode::Unit, E, 1, true, false);                        \
    break;                                                                     \
  case RISCV::VLSE##E##_V:                                                     \
    liftVMemAccess(VAddrMode::Strided, E, 1, false, false);                    \
    break;                                                                     \
  case RISCV::VSSE##E##_V:                                                     \
    liftVMemAccess(VAddrMode::Strided, E, 1, true, false);                     \
    break;                                                                     \
  case RISCV::VLUXEI##E##_V:                                                   \
    liftVMemAccess(VAddrMode::Indexed, E, 1, false, false);                    \
    break;                                                                     \
  case RISCV::VLOXEI##E##_V:                                                   \
    liftVMemAccess(VAddrMode::Indexed, E, 1, false, true);                     \
    break;                                                                     \
  case RISCV::VSUXEI##E##_V:                                                   \
    liftVMemAccess(VAddrMode::Indexed, E, 1, true, false);                     \
    break;                                                                     \
  case RISCV::VSOXEI##E##_V:                                                   \
    liftVMemAccess(VAddrMode::Indexed, E, 1, true, true);                      \
    break;
#define VSEG(NF, W)                                                            \
  case RISCV::VLSEG##NF##E##W##_V:                                             \
    liftVMemAccess(VAddrMode::Unit, W, NF, false, false);                      \
    break;                                                                     \
  case RISCV::VSSEG##NF##E##W##_V:                                             \
    liftVMemAccess(VAddrMode::Unit, W, NF, true, false);                       \
    break;                                                                     \
  case RISCV::VLSSEG##NF##E##W##_V:                                            \
    liftVMemAccess(VAddrMode::Strided, W, NF, false, false);                   \
    break;                                                                     \
  case RISCV::VSSSEG##NF##E##W##_V:                                            \
    liftVMemAccess(VAddrMode::Strided, W, NF, true, false);                    \
    break;                                                                     \
  case RISCV::VLUXSEG##NF##EI##W##_V:                                          \
    liftVMemAccess(VAddrMode::Indexed, W, NF, false, false);                   \
    break;                                                                     \
  case RISCV::VLOXSEG##NF##EI##W##_V:                                          \
    liftVMemAccess(VAddrMode::Indexed, W, NF, false, true);                    \
    break;                                                                     \
  case RISCV::VSUXSEG##NF##EI##W##_V:                                          \
    liftVMemAccess(VAddrMode::Indexed, W, NF, true, false);                    \
    break;                                                                     \
  case RISCV::VSOXSEG##NF##EI##W##_V:                                          \
    liftVMemAccess(VAddrMode::Indexed, W, NF, true, true);                     \
    break;
#define VSEG_NF(W)                                                             \
  VSEG(2, W) VSEG(3, W) VSEG(4, W) VSEG(5, W) VSEG(6, W) VSEG(7, W) VSEG(8, W)
    VMEM_EEW(8)
    VMEM_EEW(16)
    VMEM_EEW(32)
    VMEM_EEW(64)
    VSEG_NF(8)
    VSEG_NF(16)
    VSEG_NF(32)
    VSEG_NF(64)
#undef VSEG_NF
#undef VSEG
#undef VMEM_EEW

#define WHOLE_REG_LOAD(N, E)                                                   \
  case RISCV::VL##N##RE##E##_V:                                                \
    liftVWholeRegLoadStore(N, E, false);                                       \
    break;
#define WHOLE_REG_LOADS(N)                                                     \
  WHOLE_REG_LOAD(N, 8)                                                         \
  WHOLE_REG_LOAD(N, 16)                                                        \
  WHOLE_REG_LOAD(N, 32)                                                        \
  WHOLE_REG_LOAD(N, 64)
    WHOLE_REG_LOADS(1)
    WHOLE_REG_LOADS(2)
    WHOLE_REG_LOADS(4)
    WHOLE_REG_LOADS(8)
#undef WHOLE_REG_LOADS
#undef WHOLE_REG_LOAD

  case RISCV::VLM_V:
    liftVMaskLoadStore(false);
    break;
  case RISCV::VSM_V:
    liftVMaskLoadStore(true);
    break;

  case RISCV::VS1R_V:
    liftVWholeRegLoadStore(1, 8, true);
    break;
  case RISCV::VS2R_V:
    liftVWholeRegLoadStore(2, 8, true);
    break;
  case RISCV::VS4R_V:
    liftVWholeRegLoadStore(4, 8, true);
    break;
  case RISCV::VS8R_V:
    liftVWholeRegLoadStore(8, 8, true);
    break;

  case RISCV::VMV1R_V:
    liftVMvWholeReg(1);
    break;
  case RISCV::VMV2R_V:
    liftVMvWholeReg(2);
    break;
  case RISCV::VMV4R_V:
    liftVMvWholeReg(4);
    break;
  case RISCV::VMV8R_V:
    liftVMvWholeReg(8);
    break;

    /*
     * Vector floating-point instructions
     */

#define VF_VV_VF(NAME, OP)                                                     \
  case RISCV::NAME##_VV:                                                       \
  case RISCV::NAME##_VF:                                                       \
    liftVFBinary(VFOp::OP);                                                    \
    break;
    VF_VV_VF(VFADD, Add)
    VF_VV_VF(VFSUB, Sub)
    VF_VV_VF(VFMUL, Mul)
    VF_VV_VF(VFDIV, Div)
    VF_VV_VF(VFMIN, Min)
    VF_VV_VF(VFMAX, Max)
    VF_VV_VF(VFSGNJ, SgnJ)
    VF_VV_VF(VFSGNJN, SgnJN)
    VF_VV_VF(VFSGNJX, SgnJX)
#undef VF_VV_VF
  case RISCV::VFRSUB_VF:
    liftVFBinary(VFOp::RSub);
    break;
  case RISCV::VFRDIV_VF:
    liftVFBinary(VFOp::RDiv);
    break;

  case RISCV::VFSQRT_V:
    liftVFUnary(/*isClass=*/false);
    break;
  case RISCV::VFCLASS_V:
    liftVFUnary(/*isClass=*/true);
    break;

#define VFMAC(NAME, OP)                                                        \
  case RISCV::NAME##_VV:                                                       \
  case RISCV::NAME##_VF:                                                       \
    liftVFMulAdd(VFMacOp::OP);                                                 \
    break;
    VFMAC(VFMACC, Macc)
    VFMAC(VFNMACC, NMacc)
    VFMAC(VFMSAC, Msac)
    VFMAC(VFNMSAC, NMsac)
    VFMAC(VFMADD, Madd)
    VFMAC(VFNMADD, NMadd)
    VFMAC(VFMSUB, Msub)
    VFMAC(VFNMSUB, NMsub)
#undef VFMAC

#define VFCMP(NAME, PRED)                                                      \
  case RISCV::NAME:                                                            \
    liftVFCompare(FCmpInst::PRED);                                             \
    break;
    VFCMP(VMFEQ_VV, FCMP_OEQ)
    VFCMP(VMFEQ_VF, FCMP_OEQ)
    VFCMP(VMFNE_VV, FCMP_UNE)
    VFCMP(VMFNE_VF, FCMP_UNE)
    VFCMP(VMFLT_VV, FCMP_OLT)
    VFCMP(VMFLT_VF, FCMP_OLT)
    VFCMP(VMFLE_VV, FCMP_OLE)
    VFCMP(VMFLE_VF, FCMP_OLE)
    VFCMP(VMFGT_VF, FCMP_OGT)
    VFCMP(VMFGE_VF, FCMP_OGE)
#undef VFCMP

  case RISCV::VFMV_V_F:
    liftVFMvVF();
    break;
  case RISCV::VFMV_S_F:
    liftVFMvSF();
    break;
  case RISCV::VFMV_F_S:
    liftVFMvFS();
    break;
  case RISCV::VFMERGE_VFM:
    liftVFMerge();
    break;
  // these are the integer instructions with an f register operand, which
  // readVOperand() and liftVSlide1() read
  case RISCV::VFSLIDE1UP_VF:
    liftVSlide1(true);
    break;
  case RISCV::VFSLIDE1DOWN_VF:
    liftVSlide1(false);
    break;

#define VFCVT(NAME, KIND, SIGNED, WIDTH)                                       \
  case RISCV::NAME:                                                            \
    liftVFCvt(VFCvtKind::KIND, SIGNED, WIDTH);                                 \
    break;
    VFCVT(VFCVT_XU_F_V, FToI, false, 0)
    VFCVT(VFCVT_X_F_V, FToI, true, 0)
    VFCVT(VFCVT_RTZ_XU_F_V, FToIRtz, false, 0)
    VFCVT(VFCVT_RTZ_X_F_V, FToIRtz, true, 0)
    VFCVT(VFCVT_F_XU_V, IToF, false, 0)
    VFCVT(VFCVT_F_X_V, IToF, true, 0)
    VFCVT(VFWCVT_XU_F_V, FToI, false, 1)
    VFCVT(VFWCVT_X_F_V, FToI, true, 1)
    VFCVT(VFWCVT_RTZ_XU_F_V, FToIRtz, false, 1)
    VFCVT(VFWCVT_RTZ_X_F_V, FToIRtz, true, 1)
    VFCVT(VFWCVT_F_XU_V, IToF, false, 1)
    VFCVT(VFWCVT_F_X_V, IToF, true, 1)
    VFCVT(VFWCVT_F_F_V, FToF, false, 1)
    VFCVT(VFNCVT_XU_F_W, FToI, false, -1)
    VFCVT(VFNCVT_X_F_W, FToI, true, -1)
    VFCVT(VFNCVT_RTZ_XU_F_W, FToIRtz, false, -1)
    VFCVT(VFNCVT_RTZ_X_F_W, FToIRtz, true, -1)
    VFCVT(VFNCVT_F_XU_W, IToF, false, -1)
    VFCVT(VFNCVT_F_X_W, IToF, true, -1)
    VFCVT(VFNCVT_F_F_W, FToF, false, -1)
    VFCVT(VFNCVT_ROD_F_F_W, FToFRod, false, -1)
#undef VFCVT
  // Zvfbfmin
  case RISCV::VFWCVTBF16_F_F_V:
    liftVFCvt(VFCvtKind::FToF, false, 1, FPFormat::BFloat);
    break;
  case RISCV::VFNCVTBF16_F_F_W:
    liftVFCvt(VFCvtKind::FToF, false, -1, FPFormat::BFloat);
    break;

#define VFWIDE(NAME, OP, WIDEVS2)                                              \
  case RISCV::NAME:                                                            \
    liftVFWidenBinary(VFOp::OP, WIDEVS2);                                      \
    break;
    VFWIDE(VFWADD_VV, Add, false)
    VFWIDE(VFWADD_VF, Add, false)
    VFWIDE(VFWSUB_VV, Sub, false)
    VFWIDE(VFWSUB_VF, Sub, false)
    VFWIDE(VFWADD_WV, Add, true)
    VFWIDE(VFWADD_WF, Add, true)
    VFWIDE(VFWSUB_WV, Sub, true)
    VFWIDE(VFWSUB_WF, Sub, true)
    VFWIDE(VFWMUL_VV, Mul, false)
    VFWIDE(VFWMUL_VF, Mul, false)
#undef VFWIDE

#define VFWMAC(NAME, OP)                                                       \
  case RISCV::NAME##_VV:                                                       \
  case RISCV::NAME##_VF:                                                       \
    liftVFWidenMulAdd(VFMacOp::OP);                                            \
    break;
    VFWMAC(VFWMACC, Macc)
    VFWMAC(VFWNMACC, NMacc)
    VFWMAC(VFWMSAC, Msac)
    VFWMAC(VFWNMSAC, NMsac)
#undef VFWMAC
  // Zvfbfwma
  case RISCV::VFWMACCBF16_VV:
  case RISCV::VFWMACCBF16_VF:
    liftVFWidenMulAdd(VFMacOp::Macc, FPFormat::BFloat);
    break;

  case RISCV::VFREDOSUM_VS:
    liftVFReduce(VFRedOp::OSum, /*widen=*/false);
    break;
  case RISCV::VFREDMIN_VS:
    liftVFReduce(VFRedOp::Min, /*widen=*/false);
    break;
  case RISCV::VFREDMAX_VS:
    liftVFReduce(VFRedOp::Max, /*widen=*/false);
    break;
  case RISCV::VFWREDOSUM_VS:
    liftVFReduce(VFRedOp::OSum, /*widen=*/true);
    break;
  case RISCV::VFREDUSUM_VS:
  case RISCV::VFWREDUSUM_VS:
    vectorError("unordered floating-point reductions are not supported: "
                "their rounded result depends on an unspecified order of "
                "evaluation");

  default:
    visitError();
  }
}
