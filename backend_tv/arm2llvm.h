#pragma once

#include "backend_tv/mc2llvm.h"

#include <vector>

// avoid collisions with the upstream AArch64 namespace
namespace llvm::AArch64 {
const unsigned N = 100000000;
const unsigned Z = 100000001;
const unsigned C = 100000002;
const unsigned V = 100000003;
} // namespace llvm::AArch64

namespace lifter {

// the entry for opcode in a lifter's table of per-opcode facts: an array
// of structs whose first member is `unsigned opcode`
template <typename T, size_t N>
const T &lookupOpcode(const T (&table)[N], unsigned opcode) {
  for (auto &entry : table)
    if (entry.opcode == opcode)
      return entry;
  llvm_unreachable("opcode missing from its lifter's table");
}

class arm2llvm final : public mc2llvm {
  // Implemented library pseudocode for signed satuaration from A64 ISA manual
  std::tuple<llvm::Value *, bool> SignedSatQ(llvm::Value *i, unsigned bitWidth);

  // Implemented library pseudocode for unsigned satuaration from A64 ISA manual
  std::tuple<llvm::Value *, bool> UnsignedSatQ(llvm::Value *i,
                                               unsigned bitWidth);

  // Implemented library pseudocode for satuaration from A64 ISA manual
  std::tuple<llvm::Value *, bool> SatQ(llvm::Value *i, unsigned bitWidth,
                                       bool isSigned);

  bool isSIMDandFPRegOperand(llvm::MCOperand &op);

  // onStack: the value is an argument in a stack slot, not in a register
  static unsigned narrowExtWidth(unsigned width, bool onStack);
  llvm::Value *enforceSExtZExt(llvm::Value *V, bool isSExt, bool isZExt,
                               bool onStack);
  llvm::Value *enforceSExtZExt(llvm::Value *V, bool isSExt,
                               bool isZExt) override {
    return enforceSExtZExt(V, isSExt, isZExt, false);
  }
  llvm::Value *checkIntegerABI(llvm::Value *V, llvm::Type *ty, bool isSExt,
                               bool isZExt, bool onStack = false);

  std::tuple<llvm::Value *, int, llvm::Value *> getStoreParams();

  // Creates instructions to store val in memory pointed by base + offset
  // offset and size are in bytes
  void storeToMemoryImmOffset(llvm::Value *base, uint64_t offset, uint64_t size,
                              llvm::Value *val);

  unsigned decodeRegSet(unsigned r);

  llvm::Value *tblHelper2(std::vector<llvm::Value *> &tbl, llvm::Value *idx,
                          unsigned i, llvm::Value *dflt);

  // dflt is the result for an out-of-range index; nullptr means zero (TBL)
  llvm::Value *tblHelper(std::vector<llvm::Value *> &tbl, llvm::Value *idx,
                         llvm::Value *dflt = nullptr);

  std::tuple<llvm::Value *, int> getParamsLoadImmed();

  llvm::Value *makeLoadWithOffset(llvm::Value *base, llvm::Value *offset,
                                  int size);

  llvm::Value *makeLoadWithOffset(llvm::Value *base, int offset, unsigned size);

  std::tuple<llvm::Value *, llvm::Value *, llvm::Value *> getParamsStoreReg();

  void doIndirectCall();

  // lift a function return
  void doReturn();
  void doReturn(llvm::Value *returnAddress);
  CCAssigner::Target ccTarget() const override {
    return CCAssigner::Target::AArch64;
  }

  // jump tables; see mc2llvm::findDispatches()
  unsigned jtReg(unsigned Reg) override;
  std::optional<unsigned> jtBranchReg(const llvm::MCInst &I) override;
  std::optional<std::pair<unsigned, JTVal>>
  jtTransfer(const llvm::MCInst &I, const JTState &S) override;

  bool isGOT(uint16_t spec);

  std::tuple<llvm::Value *, llvm::Value *, llvm::Value *, llvm::Value *>
  FPCompare(llvm::Value *a, llvm::Value *b);

  std::tuple<llvm::Value *, llvm::Value *, llvm::Value *, llvm::Value *>
  splitImmNZCV(uint64_t imm_flags);

  enum ExtendType { SXTB, SXTH, SXTW, SXTX, UXTB, UXTH, UXTW, UXTX };

  // Follows the "Library pseudocode for aarch64/instrs/extendreg/ExtendReg"
  // from ARM manual
  // val is always 64 bits and shiftAmt is always 0-4
  llvm::Value *extendAndShiftValue(llvm::Value *val, enum ExtendType extType,
                                   int shiftAmt);

  std::tuple<llvm::Value *, llvm::Value *> getParamsLoadReg();

  // From https://github.com/agustingianni/retools
  uint64_t VFPExpandImm(uint64_t imm8, unsigned N);

  // From https://github.com/agustingianni/retools
  // Implementation of: bits(64) AdvSIMDExpandImm(bit op, bits(4) cmode, bits(8)
  // imm8)
  uint64_t AdvSIMDExpandImm(unsigned op, unsigned cmode, unsigned imm8);

  std::vector<llvm::Value *> marshallArgs(llvm::FunctionType *fTy,
                                          const llvm::CallInst &llvmCI) override;

  void checkCall(llvm::FunctionCallee FC,
                 llvm::CallingConv::ID siteCC) override;
  void clobberCallerSaved(llvm::FunctionCallee FC,
                          llvm::CallingConv::ID siteCC) override;
  void writeIntReturnReg(unsigned idx, llvm::Value *V) override;
  void writeFPOrVectorReturn(llvm::Value *V, const ArgLoc &loc) override;

  unsigned branchInst() override;

  // decodeCFAExpression() isn't overridden: SVE frames, which are what
  // use CFA expressions on AArch64, fall back to a fixed stack size
  llvm::MCRegister stackPointerReg() override;
  llvm::MCRegister framePointerReg() override;

  void checkCallingConv(llvm::CallingConv::ID cc) override;

  llvm::Value *conditionHolds(uint64_t cond);

  std::tuple<llvm::Value *, std::tuple<llvm::Value *, llvm::Value *,
                                       llvm::Value *, llvm::Value *>>
  addWithCarry(llvm::Value *l, llvm::Value *r, llvm::Value *carryIn);

  void setV(llvm::Value *V);

  void setZ(llvm::Value *V);

  void setN(llvm::Value *V);

  void setC(llvm::Value *V);

  void setZUsingResult(llvm::Value *V);

  void setNUsingResult(llvm::Value *V);

  llvm::Value *getV();

  llvm::Value *getZ();

  llvm::Value *getN();

  llvm::Value *getC();

  // Creates LLVM IR instructions which take two values with the same
  // number of bits, bit casting them to vectors of numElts elements
  // of size eltSize and doing an operation on them. In cases where
  // LLVM does not have an appropriate vector instruction, we perform
  // the operation element-wise.
  llvm::Value *
  createVectorOp(std::function<llvm::Value *(llvm::Value *, llvm::Value *)> op,
                 llvm::Value *a, llvm::Value *b, unsigned eltSize,
                 unsigned numElts, bool elementWise, extKind ext,
                 bool splatImm2, bool immShift, bool isUpper,
                 bool operandTypesDiffer);

  llvm::Value *createSIMDRightShiftImm(llvm::Value *a, uint64_t shiftAmt,
                                       bool isSigned);

  llvm::Value *getIndexedElement(unsigned idx, unsigned eltSize, unsigned reg);

  llvm::Value *getIndexedFPElement(unsigned idx, unsigned eltSize,
                                   unsigned reg);

  // Returns bitWidth corresponding the registers
  unsigned getRegSize(unsigned Reg);

  // Maps ARM registers to backing registers
  unsigned mapRegToBackingReg(unsigned Reg);

  // return pointer to the backing store for a register, doing the
  // necessary de-aliasing
  llvm::Value *dealiasReg(unsigned Reg);

  // always does a full-width read
  //
  // TODO eliminate all uses of this and rename readFromRegTyped to readFromReg
  llvm::Value *readFromRegOld(unsigned Reg);

  llvm::Value *readFromRegTyped(unsigned Reg, llvm::Type *ty);

  llvm::Value *readPtrFromReg(unsigned Reg);

  // read the base register of a load or store; if it is SP, first check
  // that SP is 16-byte aligned, as the ISA's CheckSPAlignment() does
  llvm::Value *readBaseFromReg(unsigned Reg);

  void checkSPAlignment();

  void updateReg(llvm::Value *V, uint64_t reg, bool SExt = false);

  // the width, in bits, of the register that operand idx names
  unsigned getOperandRegSize(int idx);

  // read operand idx as an integer. a register is read at its own width
  // (32 bits for W5, 64 for D5); an immediate is materialized with immSize
  // bits, which the caller must supply since an immediate has no width of
  // its own. immSize is ignored for other operands
  llvm::Value *readFromOperand(int idx, unsigned immSize = 0);

  // read register operand idx as a scalar FP value of the register's width
  llvm::Value *readFromFPOperand(int idx);

  llvm::Value *readFromVecOperand(int idx, unsigned eltSize, unsigned numElts,
                                  bool isUpperHalf = false, bool isFP = false);

  // write a value back to the destination register of the instruction
  // currently being lifted, sign-extending to the register width if
  // asked to
  void updateOutputReg(llvm::Value *V, bool SExt = false);

  llvm::Value *splatImm(llvm::Value *v, unsigned numElts, unsigned eltSize,
                        bool shift);

  bool has_s(int instr);

  // decodeBitMasks - Decode a logical immediate value in the form
  // "N:immr:imms" (where the immr and imms fields are each 6 bits) into the
  // integer value it represents with regSize bits. Implementation of the
  // DecodeBitMasks function from the ARMv8 manual. Pass immediate=false
  // for the bitfield instructions (BFM/SBFM/UBFM), which permit the
  // S == esize-1 encoding that is reserved for logical immediates.
  std::pair<uint64_t, uint64_t> decodeBitMasks(uint64_t val, unsigned regSize,
                                               bool immediate = true);

  // from getShiftType/getShiftValue:
  // https://github.com/llvm/llvm-project/blob/93d1a623cecb6f732db7900baf230a13e6ac6c6a/llvm/lib/Target/AArch64/MCTargetDesc/AArch64AddressingModes.h#L74
  llvm::Value *regShift(llvm::Value *value, int encodedShift);

  void platformInit() override;
  void createRegisterFile();

  // entry values of the low 64 bits of v8-v15 (that is, d8-d15), which
  // AAPCS64 makes callee-saved; doReturn() checks them
  llvm::Value *initialVecLo[8]{nullptr};

  /*
   * source-side inline asm hooks (arm2llvm_inline_asm.cpp); see
   * mc2llvm_inline_asm.cpp. the register classes are GPRs (0), indexed by
   * encoding, with 31 standing for SP and 32 for XZR, and FP/SIMD
   * registers (1)
   */
  enum AsmRegClass : unsigned { AsmGPR = 0, AsmFPR = 1 };
  static constexpr unsigned AsmSP = 31, AsmZR = 32;
  // the backing register for GPR number idx
  unsigned asmGPR(unsigned idx);
  std::unique_ptr<mc2llvm> createInlineAsmLifter(
      llvm::Function *fn, std::unique_ptr<llvm::MemoryBuffer> MB,
      std::unordered_map<unsigned, llvm::Instruction *> &lm) override;
  std::optional<AsmReg> parseAsmRegName(llvm::StringRef name) override;
  bool vetAsmFixedReg(AsmReg r, bool isClobber) override;
  bool isIgnoredAsmClobber(llvm::StringRef name) override;
  std::vector<unsigned> asmRegPool(unsigned rc) override;
  bool classifyAsmConstraint(llvm::StringRef code, AsmOperand &op) override;
  std::optional<int64_t> asmImmediate(llvm::StringRef code,
                                      llvm::ConstantInt *v) override;
  unsigned asmGroupSize(unsigned rc, llvm::Type *ty) override;
  std::string printAsmOperand(const AsmOperand &op, char mod) override;
  void createAsmMachineState() override;
  void writeAsmInput(const AsmOperand &op, llvm::Value *v) override;
  std::vector<AsmCheckedReg> asmPreservedRegs() override;
  llvm::Value *readAsmOutput(const AsmOperand &op) override;

  void checkArgSupport(llvm::Argument &arg) override;
  void checkRetSupport(llvm::Type *ty) override;
  void checkCalleeArgSupport(llvm::Type *ty) override;
  void checkTypeSupport(llvm::Type *ty) override;
  void checkShortVectorTy(llvm::FixedVectorType *Ty);
  void checkCallVectorTy(llvm::Type *ty);

  void lift(llvm::MCInst &I) override;
  void lift_add(unsigned opcode);
  void lift_adc_sbc(unsigned opcode);
  void lift_branch();
  void lift_bcc();
  void lift_mrs();
  void lift_msr();
  void lift_asrv();
  void lift_sub(unsigned opcode);
  void lift_csel();
  void lift_and(unsigned opcode);
  void lift_madd();
  void lift_umadd();
  void lift_smaddl();
  void lift_msubl(unsigned opcode);
  void lift_mulh(unsigned opcode);
  void lift_msub();
  void lift_sbfm();
  void lift_ccmp();
  void lift_eori();
  void lift_eorr();
  void lift_ccmn();
  void lift_csinv_csneg(unsigned opcode);
  void lift_csinc();
  void rejectSymbolicMovImm(int idx);
  void lift_movz();
  void lift_movn();
  void lift_movk(unsigned opcode);
  void lift_bfm();
  void lift_ubfm();
  void lift_orn();
  void lift_lsrv();
  void lift_lslv();
  void lift_orri();
  void lift_orrr();
  void lift_udiv();
  void lift_sdiv();
  void lift_eon_bic(unsigned opcode);
  void lift_clz();
  void lift_cls();
  void lift_rev();
  void lift_rbit();
  void lift_ror();
  void lift_extr();
  void lift_rev16();
  void lift_rev32();
  void lift_ld1r(unsigned opcode);
  void lift_ld1(unsigned opcode);
  void lift_ldr3(unsigned opcode);
  void lift_ldr2(unsigned opcode);
  void lift_ldu1(unsigned opcode);
  void lift_ldr1(unsigned opcode);
  void lift_ld2(unsigned opcode);
  void lift_str_1(unsigned opcode);
  void lift_str_2(unsigned opcode);
  void lift_str_3(unsigned opcode);
  void lift_str_4(unsigned opcode);
  void lift_str_5(unsigned opcode);
  void lift_stp_1(unsigned opcode);
  void lift_stp_2(unsigned opcode);
  void lift_ldp_1(unsigned opcode);
  void lift_ldp_2(unsigned opcode);
  [[noreturn]] void rejectPointerAuth();
  void lift_adrp();
  std::string pageTagName(const SymbolOperand &sym);
  std::pair<llvm::Value *, uint16_t> getSymbolAddress(int baseIdx, int symIdx);
  void lift_adr();
  void lift_cbz();
  void lift_tbz(unsigned opcode);
  void lift_cbnz();
  void lift_ins_gpr(unsigned opcode);
  void lift_ins_lane(unsigned opcode);
  void lift_fneg();
  void lift_fp_to_int(unsigned opcode);
  void lift_fcvt_4();
  void lift_fcvtxn();
  void lift_fcvt_vec(unsigned opcode);
  llvm::Value *armConvertRoundOdd(llvm::Value *op, llvm::Type *dstTy);
  void lift_frint(unsigned opcode);
  void lift_int_to_fp(unsigned opcode);
  void lift_fmov_1();
  void lift_fmov_high(unsigned opcode);
  void lift_fmov_half();
  void lift_fmov_2(unsigned opcode);
  void lift_fmov_3(unsigned opcode);
  void lift_fabs();
  llvm::Value *createArmFPMinMax(llvm::Value *a, llvm::Value *b, bool isMin,
                                 bool isNum);
  llvm::Value *armQuietNaN(llvm::Value *nan);
  llvm::Value *armProcessNaNs(llvm::Value *a, llvm::Value *b);
  llvm::Value *armDefaultNaN(llvm::Type *ty);
  llvm::Value *armMulAdd(llvm::Value *addend, llvm::Value *op1,
                         llvm::Value *op2);
  llvm::Value *armBinopNaNs(llvm::Value *a, llvm::Value *b, llvm::Value *res);
  llvm::Value *armConvertNaN(llvm::Value *op, llvm::Type *dstTy);
  void lift_fminmax(unsigned opcode);
  void lift_fminmax_pairwise(unsigned opcode);
  void lift_fpbinop(unsigned opcode);
  void lift_fmul_idx(unsigned opcode);
  void lift_fmla_mls(unsigned opcode);
  void lift_fnm(unsigned opcode);
  void lift_fsqrt();
  // most vector FP arithmetic, in every arrangement: 4h, 8h, 2s, 4s, 2d
  void lift_vec_fp(unsigned opcode);
  void lift_bfcvt();
  llvm::Value *armSqrt(llvm::Value *a);
  // FPRoundInt with the rounding of FRINT<kind>, kind one of AIMNPXZ
  llvm::Value *armRoundInt(llvm::Value *v, char kind);
  void lift_fcmp(unsigned opcode);
  void lift_fccmp();
  void lift_smov_vi(unsigned opcode);
  void lift_umov_vi(unsigned opcode);
  void lift_mvni(unsigned opcode);
  void lift_mvni_msl(unsigned opcode);
  void lift_movi_msl(unsigned opcode);
  void lift_movi_1();
  void lift_movi_2();
  void lift_movi_3();
  void lift_movi_4();
  void lift_movi_5();
  void lift_movi_6();
  void lift_movi_7();
  void lift_ext_1();
  void lift_ext_2();
  void lift_rev64_1();
  void lift_rev64_2();
  void lift_rev64_3();
  void lift_rev64_4();
  void lift_rev64_5();
  void lift_rev64_6();
  void lift_rev32_1();
  void lift_rev32_2();
  void lift_rev32_3();
  void lift_rev32_4();
  void lift_rev16_1();
  void lift_rev16_2();
  void lift_dup8();
  void lift_dup16();
  void lift_dup32();
  void lift_dup64();
  void lift_dup88();
  void lift_dup168();
  void lift_dup816();
  void lift_dup416();
  void lift_dup432();
  void lift_dup232();
  void lift_dup264();
  void lift_dup232lane();
  void lift_dup264lane();
  void lift_dup416lane();
  void lift_dup432lane();
  void lift_dup88lane();
  void lift_dup816lane();
  void lift_dup168lane();
  void lift_bif1();
  void lift_bif2();
  void lift_bif3();
  void lift_fcm(unsigned opcode);
  void lift_cm(unsigned opcode);
  void lift_tbl(unsigned opcode);
  void lift_xhn(unsigned opcode);
  void lift_vec_binop(unsigned opcode);
  void lift_addp();
  void lift_uzp(unsigned opcode);
  void lift_vec_mul(unsigned opcode);
  void lift_vec_mls(unsigned opcode);
  void lift_vec_mla(unsigned opcode);
  void lift_trn(unsigned opcode);
  void lift_vec_minmax(unsigned upcode);
  void lift_more_vec_binops(unsigned opcode);
  void lift_shll(unsigned opcode);
  void lift_shrn(unsigned opcode);
  void lift_sli_sri(unsigned opcode);
  void lift_mls(unsigned opcode);
  void lift_mla(unsigned opcode);
  void lift_abal_abdl(unsigned opcode);
  void lift_mlal_mlsl_idx(unsigned opcode);
  void lift_mlal_mlsl(unsigned opcode);
  void lift_aba_abd(unsigned opcode);
  void lift_ssra(unsigned opcode);
  void lift_usra(unsigned opcode);
  void lift_zip1(unsigned opcode);
  void lift_zip2(unsigned opcode);
  void lift_addp(unsigned opcode);
  void lift_xtn(unsigned opcode);
  void lift_qxtn(unsigned opcode);
  void lift_unary_vec(unsigned opcode);
  llvm::Value *unsignedEstimate(llvm::Value *elt, bool isRecip);
  void lift_uqadd(unsigned opcode);
  void lift_uqsub(unsigned opcode);
  void lift_sqadd(unsigned opcode);
  void lift_sqsub(unsigned opcode);
  void lift_mull(unsigned opcode);
  llvm::Value *satToWidth(llvm::Value *v, unsigned eltSize, bool toUnsigned);
  llvm::Value *satRShr(llvm::Value *v, llvm::Value *shift, bool round,
                       bool isSigned);
  llvm::Value *readSatIndexed(int opIdx, unsigned eltSize, unsigned numElts,
                              unsigned laneIdx);
  llvm::Value *satDoubledProduct(llvm::Value *a, llvm::Value *b, unsigned W);
  void lift_sat_unary(unsigned opcode);
  void lift_sat_narrow(unsigned opcode);
  void lift_sat_shift_imm(unsigned opcode);
  void lift_sat_shift_reg(unsigned opcode);
  void lift_sqdmulh(unsigned opcode);
  void lift_sqdmull(unsigned opcode);
  void lift_sqrdmlah(unsigned opcode);
  void lift_dot(unsigned opcode);

public:
  arm2llvm(llvm::Function *srcFn, std::unique_ptr<llvm::MemoryBuffer> MB,
           std::unordered_map<unsigned, llvm::Instruction *> &lineMap,
           std::ostream *out, llvm::TargetMachine &TM, LiftOptions options);
};

} // end namespace lifter
