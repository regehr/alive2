#pragma once

/*
 * primary references for this lifter are the user mode ISA reference:
 *
 * https://drive.google.com/file/d/1uviu1nH-tScFfgrovvFCrj7Omv8tFtkp/view
 *
 * and the ABI document:
 *
 * https://drive.google.com/file/d/1Ja_Tpp_5Me583CGVD-BIZMlgGBnlKU4R/view
 *
 * this thread has some useful details about setting up a RISCV
 * execution environment:
 *
 * https://www.reddit.com/r/RISCV/comments/10k805c/how_can_i_buildrun_riscv_assembly_on_macos/
 */

#include "backend_tv/mc2llvm.h"

#include <cstdint>
#include <map>
#include <optional>
#include <set>
#include <string>

namespace lifter {

class riscv2llvm final : public mc2llvm {
  llvm::Value *initialFPReg[32]{nullptr};

  // RVV state. VLEN, the width of each vector register in bits, is fixed
  // for the whole lift at 64 * vscale (LLVM's RVV mapping), and is set in
  // platformInit(). Each of V0-V31 is backed by an iVLEN alloca. code that
  // uses it must set usesVLEN, which lookupVReg(), numVElts(), and
  // getVLENB() do.
  unsigned VLEN{0};

  // true if the function is riscv_vector_cc, and so follows the psABI's
  // vector calling convention variant, which makes v1-v7 and v24-v31
  // callee-saved. their values on entry are kept here
  bool usesVectorCC{false};
  llvm::Value *initialVReg[32]{nullptr};
  static bool isCalleeSavedVReg(unsigned idx) {
    return (idx >= 1 && idx <= 7) || idx >= 24;
  }

  // a vector register operand names one register, an LMUL>1 group (VnM2,
  // VnM4, VnM8), or a segment tuple; all of these cover a contiguous run
  // of architectural registers starting at `first`
  struct VRegRange {
    unsigned first;
    unsigned count;
  };

  // vtype is tracked statically: most RVV instructions take their element
  // width and register grouping from vtype rather than from their encoding,
  // and the lifter has to know these to pick LLVM types. a program point's
  // possible vtypes are the immediates of the vset{i}vlis that reach it, or
  // unknown if a path from the entry, a call, or vsetvl does. where there are
  // several, an instruction that depends on vtype is lifted once for each.
  // vector instructions at a point with unknown vtype are not lifted. see
  // riscv2llvm_vector.cpp
  struct VConfig {
    unsigned vtype;
    unsigned SEW;
    int LMULLog2;
    bool tailAgnostic;
    bool maskAgnostic;
  };
  static constexpr int64_t VTypeUnknown = -1;
  // empty if unreached; if VTypeUnknown is a member, it is the only one
  using VTypeSet = std::set<int64_t>;
  std::map<const MCBasicBlock *, VTypeSet> vtypeIn;
  VTypeSet curVTypes{VTypeUnknown};
  const MCBasicBlock *curVTypeBB{nullptr};

  // inactive element accesses are redirected here, so that a vector memory
  // instruction touches memory only for its active elements
  llvm::Value *vScratch{nullptr};

  // write a value back to the destination register of the instruction
  // currently being lifted, sign-extending to the register width if
  // asked to
  void updateOutputReg(llvm::Value *V, bool SExt = false);

  void checkCall(llvm::FunctionCallee FC,
                 llvm::CallingConv::ID siteCC) override;
  void clobberCallerSaved(llvm::FunctionCallee FC,
                          llvm::CallingConv::ID siteCC) override;
  void writeIntReturnReg(unsigned idx, llvm::Value *V) override;
  void writeFPOrVectorReturn(llvm::Value *V, const ArgLoc &loc) override;
  void doIndirectCall();
  void checkStackAlignment();

  // the opcode dispatcher (riscv2llvm_insns.cpp)
  void lift(llvm::MCInst &I) override;

  // scalar integer instructions (riscv2llvm_int.cpp)
  void liftJump(unsigned opcode);
  void liftTail();
  void liftJALR();
  void liftBranch(llvm::CmpInst::Predicate pred);
  void liftLoad(unsigned bits, bool sExt);
  void liftStore(unsigned bits);
  void liftLUI();
  void liftAUIPC();
  void liftIntBinary(unsigned opcode);
  void liftIntBinaryW(unsigned opcode);
  void liftADDI();
  void liftIntBinaryImm(unsigned opcode);
  void liftADDIW();
  void liftShiftImmW(unsigned opcode);
  void liftSetLessThan(llvm::CmpInst::Predicate pred, bool isImm);
  void liftCZero(bool ifZero);
  void liftMulH(unsigned opcode);
  void liftMul(unsigned opcode);
  void liftDivRem(unsigned opcode);
  void liftAddUW();
  void liftBitCount(unsigned opcode);
  void liftBitManip(unsigned opcode);
  void liftBitManipImm(unsigned opcode);
  void liftOrcB();
  void liftIntUnary(unsigned opcode);
  void liftMinMax(unsigned opcode);
  void liftLogicNot(unsigned opcode);
  void liftShAdd(unsigned shamt, bool isUW);
  void liftPack(unsigned opcode);
  void liftClmul(unsigned opcode);
  void liftZcmpPushPop(unsigned opcode);
  void liftZcmpMove(unsigned opcode);

  // riscv2llvm_crypto.cpp
  enum class CryptoSbox { AESFwd, AESInv, SM4 };
  llvm::Value *sboxLookup(llvm::Value *bytes, const uint8_t *table);
  llvm::Value *sboxLookup(llvm::Value *bytes, CryptoSbox box);
  llvm::Value *aesXt2(llvm::Value *v);
  llvm::Value *aesGFMul(llvm::Value *v, unsigned c);
  llvm::Value *aesMixColumns(llvm::Value *bytes, bool inverse);
  void liftXperm(unsigned opcode);
  void liftAES64Round(unsigned opcode);
  void liftAES64IM();
  void liftAES64KS1I();
  void liftAES64KS2();
  void liftCryptoSigma(unsigned opcode);
  void liftSM4(unsigned opcode);
  struct VecCryptoCfg {
    VConfig cfg;
    unsigned EGS, n, groups;
    llvm::Value *vl;
  };
  VecCryptoCfg vecCryptoSetup(std::initializer_list<unsigned> sews,
                              unsigned EGW, const char *name);
  llvm::Value *readVecCryptoGroup(const VecCryptoCfg &c, int idx);
  llvm::Value *readVecCryptoScalarEG(const VecCryptoCfg &c, int idx);
  void checkVecCryptoOverlap(const VecCryptoCfg &c, int a, int b,
                             unsigned bRegs, const char *name);
  void writeVecCryptoResult(const VecCryptoCfg &c, llvm::Value *res);
  llvm::Value *aesSubWord(llvm::Value *w);
  llvm::Value *shaFn(llvm::Value *x, unsigned SEW, unsigned which);
  llvm::Value *rol32(llvm::Value *x, unsigned n);
  void liftVAES(unsigned opcode);
  void liftVAESKF(unsigned opcode);
  void liftVGCM(unsigned opcode);
  void liftVSHA2(unsigned opcode);
  void liftVSM4(unsigned opcode);
  void liftVSM3(unsigned opcode);

  // scalar floating-point instructions (riscv2llvm_float.cpp)
  llvm::Value *liftRoundingToInt(llvm::Value *src, int64_t mode);
  llvm::Value *liftRoundedFP(llvm::Intrinsic::ID id, llvm::Type *ty,
                             llvm::ArrayRef<llvm::Value *> operands,
                             int64_t mode);
  void liftFLI();
  void liftFCvtFromInt(unsigned srcBits, bool isSigned);
  void liftFCvtToInt(unsigned dstBits, bool isSigned);
  void liftFCvtModWD();
  void liftFCvtFP(FPFormat srcFmt = FPFormat::IEEE,
                  FPFormat tgtFmt = FPFormat::IEEE);
  void liftFMvToFP();
  void liftFMvFromFP();
  void liftFRound();
  void liftFSqrt();
  void liftFPBinary(llvm::Intrinsic::ID id);
  void liftFMinMax(llvm::Intrinsic::ID id);
  void liftFSgnj(bool negate);
  void liftFSgnjx();
  void liftFCompare(llvm::CmpInst::Predicate pred);
  void liftFMulAdd(bool negProduct, bool negAddend);
  void liftFClass();
  void liftFLoad();
  void liftFStore();

  void checkCallingConv(llvm::CallingConv::ID cc) override;
  void checkCodegenSupport(llvm::Function *fn) override;

  void platformInit() override;
  void createRegisterFile();

  /*
   * source-side inline asm hooks (riscv2llvm_inline_asm.cpp); see
   * mc2llvm_inline_asm.cpp. the register classes are GPRs (0), FPRs (1),
   * and vector registers (2), whose groups hold LMUL > 1 values
   */
  enum AsmRegClass : unsigned { AsmGPR = 0, AsmFPR = 1, AsmVR = 2 };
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
  ArgLoc vectorGroupLoc(const AsmOperand &op);

  unsigned branchInst() override;

  llvm::Value *enforceSExtZExt(llvm::Value *V, bool isSExt,
                               bool isZExt) override;
  llvm::Value *checkIntegerABI(llvm::Value *V, llvm::Type *ty, bool isSExt,
                               bool isZExt);

  llvm::MCRegister stackPointerReg() override;
  llvm::MCRegister framePointerReg() override;
  std::optional<std::pair<int64_t, int64_t>>
  decodeCFAExpression(llvm::StringRef expr) override;

  // lift a function return
  void doReturn();
  void doReturn(llvm::Value *returnAddress);
  CCAssigner::Target ccTarget() const override {
    return CCAssigner::Target::RISCV64;
  }

  // jump tables; see mc2llvm::findDispatches(). these see instructions
  // as the assembler left them, which may be compressed
  llvm::MCInst uncompressed(const llvm::MCInst &I);
  std::optional<unsigned> jtBranchReg(const llvm::MCInst &I) override;
  std::optional<std::pair<unsigned, JTVal>>
  jtTransfer(const llvm::MCInst &I, const JTState &S) override;
  llvm::Value *jtBranchAddress(llvm::Value *target) override;
  bool ccRVVBF16() const override {
    return hasZvfbfmin();
  }
  bool hasZvfbfmin() const {
    return STI->checkFeatures("+zvfbfmin");
  }
  bool hasZvfh() const {
    return STI->checkFeatures("+zvfh");
  }

  void checkArgSupport(llvm::Argument &arg) override;
  void checkTypeSupport(llvm::Type *ty) override;
  void checkVectorElt(llvm::VectorType *ty);
  void checkABIVectorTy(llvm::Type *ty);
  void checkRetSupport(llvm::Type *ty) override;

  // Returns bitWidth corresponding the registers
  unsigned getRegSize(unsigned Reg);

  unsigned mapRegToBackingReg(unsigned Reg);
  llvm::Value *readFromReg(unsigned Reg, llvm::Type *ty);
  llvm::Value *readFromFPReg(unsigned Reg, llvm::Type *ty);
  llvm::Value *isNaNBoxed(unsigned Reg, unsigned width);
  llvm::Value *readFPABIReg(unsigned Reg, llvm::Type *ty);
  // read register operand idx: an x register as an i64, or an f register
  // as an FP value of the register's own width (32 bits for fa0 in
  // fadd.s, 64 for fa0 in fadd.d). an f register is checked for NaN-boxing,
  // and an improperly boxed value reads as the canonical NaN, unless
  // checkNaNBox is false, as for the transfer instructions
  llvm::Value *readFromRegOperand(int idx);
  llvm::Value *readFromFPRegOperand(int idx, bool checkNaNBox = true);
  // the same, read as type ty; this is for narrow stores, pointers, and
  // the .vf vector instructions, whose f register is read at SEW
  llvm::Value *readFromRegOperand(int idx, llvm::Type *ty);
  llvm::Value *readFromFPRegOperand(int idx, llvm::Type *ty,
                                    bool checkNaNBox = true);
  llvm::Value *readPtrFromRegOperand(int idx);
  llvm::Value *lookupReg(unsigned Reg);
  llvm::Value *lookupFPReg(unsigned Reg);
  void updateReg(llvm::Value *V, uint64_t reg);
  void updateFPReg(llvm::Value *V, uint64_t reg);
  llvm::Value *canonicalizeNaN(llvm::Value *V);
  llvm::Value *readFromImmOperand(int idx, unsigned immed_width,
                                  unsigned result_width);
  // "label: auipc rd, %pcrel_hi(sym)" also writes a tag (see getHiTag()),
  // but its %pcrel_lo(label) users name the label rather than the symbol:
  // this maps each such label to the auipc's operand, and the tag is keyed
  // by label
  std::map<std::string, const llvm::MCExpr *> pcrelHi;
  // the key of the tag (see getHiTag()) that %hi(sym) writes and %lo(sym)
  // checks for
  std::string hiTagName(const SymbolOperand &sym);
  llvm::Value *getPointerFromMCExpr();
  llvm::Value *getPointerOperand();
  std::vector<llvm::Value *>
  marshallArgs(llvm::FunctionType *fTy, const llvm::CallInst &llvmCI) override;

  // RVV register file helpers. Groups are named by the index (0-31) of
  // their first register; EMUL is passed as log2(EMUL), -3 through 3.
  bool isVReg(unsigned Reg);
  VRegRange vregRange(unsigned Reg);
  llvm::Value *lookupVReg(unsigned idx);
  llvm::Value *lookupVCSR(unsigned Reg);
  llvm::Value *getVLENB();
  unsigned numVElts(unsigned EEW, int EMULLog2);
  unsigned numVRegs(int EMULLog2);
  void checkVGroup(unsigned first, unsigned EEW, int EMULLog2);
  llvm::Value *readVRegs(unsigned first, unsigned count, unsigned EEW);
  void writeVRegs(unsigned first, unsigned count, llvm::Value *vec);
  llvm::Value *readVGroup(unsigned first, unsigned EEW, int EMULLog2);
  llvm::Value *readVMask(unsigned idx, unsigned numElts);
  llvm::Value *createUnknownBoolVec(unsigned numElts);
  llvm::Value *createBodyMask(llvm::Value *vl, unsigned numElts);
  void writeVGroup(unsigned first, unsigned EEW, int EMULLog2,
                   llvm::Value *result, llvm::Value *vl, llvm::Value *mask,
                   bool tailAgnostic, bool maskAgnostic,
                   llvm::Value *keep = nullptr, llvm::Value *bodyLen = nullptr);
  void writeVMask(unsigned idx, llvm::Value *result, llvm::Value *vl,
                  llvm::Value *mask, bool maskAgnostic);

  // static vtype tracking and RVV instruction lifting
  // (riscv2llvm_vector.cpp)
  void computeVTypeDataflow();
  VTypeSet vtypeTransfer(const llvm::MCInst &I, const VTypeSet &in);
  std::optional<VConfig> decodeVType(uint64_t vtype);
  void enterVTypeBlock();
  int64_t curVType() const;
  bool dependsOnVType(const llvm::MCInst &I) const;
  void liftForEachVType(llvm::MCInst &I);
  VConfig getVConfig();
  [[noreturn]] void vectorError(const std::string &msg);
  void invalidateVectorState(bool keepCalleeSaved);
  llvm::Value *readVL();
  llvm::Value *computeVL(llvm::Value *avl, unsigned vlmax);
  llvm::Value *createVSplat(llvm::Value *scalar, unsigned numElts);
  llvm::Value *readVMaskOperand(int idx, unsigned numElts);
  void assertVAligned(llvm::Value *ptr, unsigned bytes, llvm::Value *cond);
  void liftVSet(unsigned opcode);
  void liftVWholeRegLoadStore(unsigned nregs, unsigned EEW, bool isStore);
  void liftVMaskLoadStore(bool isStore);

  // single-width integer arithmetic: vd[i] = vs2[i] op src[i]
  enum class VIntOp {
    Add,
    Sub,
    RSub,
    And,
    Or,
    Xor,
    Sll,
    Srl,
    Sra,
    MinU,
    Min,
    MaxU,
    Max,
    Mul,
    MulH,
    MulHU,
    MulHSU,
    DivU,
    Div,
    RemU,
    Rem,
    AndN,
    Rol,
    Ror,
    // Zvbc, SEW = 64 only
    ClMul,
    ClMulH,
    // saturating add and subtract; these also set vxsat
    SAddU,
    SAdd,
    SSubU,
    SSub,
  };
  // a vector register operand, for checking the overlap rules: the first
  // register of its group, its EEW (1 for a mask), and its EMUL
  struct VOperand {
    unsigned first;
    unsigned EEW;
    int EMULLog2;
  };
  std::optional<unsigned> vgroupOperand(int idx);
  VOperand vopAt(int idx, unsigned EEW, int EMULLog2);
  void addVSrc(std::vector<VOperand> &srcs, int idx, unsigned EEW,
               int EMULLog2);
  unsigned vopLast(const VOperand &o);
  bool vopOverlaps(const VOperand &a, const VOperand &b);
  void checkVSources(const std::vector<VOperand> &srcs, bool readsV0Mask);
  bool checkVOverlap(VOperand dest, const std::vector<VOperand> &srcs,
                     bool readsV0Mask);
  void rejectVOverlap(VOperand dest, const std::vector<VOperand> &srcs);
  void checkVWidenable(const VConfig &cfg);
  llvm::Value *createVExt(llvm::Value *v, unsigned bits, bool isSigned);
  llvm::Value *readVOperand(int idx, const VConfig &cfg, bool zextImm);
  llvm::Value *createVIntOp(VIntOp op, llvm::Value *a, llvm::Value *b);
  void liftVIntBinary(VIntOp op);
  void liftVIntCompare(llvm::CmpInst::Predicate pred);
  void liftVMerge();

  // widening add, subtract, and multiply; U is unsigned, SU is signed vs2
  // times unsigned vs1/rs1
  enum class VWideOp { AddU, Add, SubU, Sub, MulU, Mul, MulSU, Sll };
  enum class VMacOp { Macc, Nmsac, Madd, Nmsub };
  void liftVWidenBinary(VWideOp op, bool wideVs2);
  void liftVExtend(unsigned factor, bool isSigned);
  // Zvbb elementwise unary operations
  enum class VUnaryOp { Brev, Brev8, Rev8, Clz, Ctz, Cpop };
  void liftVIntUnary(VUnaryOp op);
  void liftVNarrowShift(bool isArith);

  // fixed-point arithmetic: the vxrm rounding mode and the vxsat flag
  bool liftVFixedPointCSR(unsigned opcode);
  llvm::Value *createVRoundoff(llvm::Value *v, llvm::Value *d, bool isSigned);
  void orIntoVXSAT(llvm::Value *saturated, llvm::Value *active);
  void liftVAveraging(bool isSub, bool isSigned);
  void liftVNarrowClip(bool isSigned);
  void liftVFracMul();
  void liftVScalingShift(bool isArith);
  void liftVMulAdd(VMacOp op);
  void liftVWidenMulAdd(bool s1Signed, bool s2Signed);
  void liftVAdcSbc(bool isSub);
  void liftVMadcMsbc(bool isSub, bool hasCarryIn);

  enum class VAddrMode { Unit, Strided, Indexed };
  void liftVMemAccess(VAddrMode mode, unsigned EEW, unsigned nf, bool isStore,
                      bool ordered);

  // mask, scalar move, slide, gather, and reduction instructions
  enum class VMaskLogicOp { And, Nand, AndN, Xor, Or, Nor, OrN, Xnor };
  enum class VRedOp { Sum, MaxU, Max, MinU, Min, And, Or, Xor };
  llvm::Value *getVLaneIndices(unsigned n);
  llvm::Value *createVDynGather(llvm::Value *src, llvm::Value *idx,
                                llvm::Value *inRange);
  llvm::Value *createZExtOrTrunc64(llvm::Value *v);
  llvm::Value *createActiveMask(llvm::Value *mask, unsigned n);
  void writeVElt0(unsigned vd, llvm::Value *scalar, const VConfig &cfg);
  void liftVMaskLogical(VMaskLogicOp op);
  void liftVMaskScalar(bool isFirst);
  void liftVId();
  void liftVMvXS();
  void liftVMvSX();
  void liftVSlide(bool up);
  void liftVSlide1(bool up);
  void liftVRGather(bool ei16);
  void liftVReduce(VRedOp op);
  void liftVWidenReduce(bool isSigned);
  enum class VSetFirstOp { Before, Including, Only };
  void liftVMaskSetFirst(VSetFirstOp op);
  void liftVIota();
  void liftVCompress();

  bool liftVCSRRS();
  void liftVMvV(unsigned opcode);
  void liftVMvWholeReg(unsigned nregs);

  // vector floating point (riscv2llvm_vector_fp.cpp). elements are held
  // in the register file as integers and bitcast to FP for arithmetic
  enum class VFOp {
    Add,
    Sub,
    RSub,
    Mul,
    Div,
    RDiv,
    Min,
    Max,
    SgnJ,
    SgnJN,
    SgnJX
  };
  enum class VFMacOp { Macc, NMacc, Msac, NMsac, Madd, NMadd, Msub, NMsub };
  static void vfMacFlags(VFMacOp op, bool &negProduct, bool &negAddend,
                         bool &overwritesMultiplicand);
  enum class VFRedOp { OSum, Min, Max };
  // FToFRod is vfncvt.rod.f.f.w: narrowing, rounding to odd
  enum class VFCvtKind { FToI, FToIRtz, IToF, FToF, FToFRod };
  bool isFPRegOperand(int idx);
  void checkVFWidth(unsigned width);
  VConfig getVFConfig();
  llvm::Value *toVF(llvm::Value *v, FPFormat fmt = FPFormat::IEEE);
  llvm::Value *toVI(llvm::Value *v);
  llvm::Value *readVFScalar(int idx, unsigned SEW,
                            FPFormat fmt = FPFormat::IEEE);
  llvm::Value *readVScalarBits(int idx, unsigned SEW);
  llvm::Value *readVFGroup(unsigned first, unsigned EEW, int EMULLog2,
                           FPFormat fmt = FPFormat::IEEE);
  llvm::Value *readVFOperand(int idx, const VConfig &cfg,
                             FPFormat fmt = FPFormat::IEEE);
  llvm::Value *createVFOp(VFOp op, llvm::Value *a, llvm::Value *b);
  llvm::Value *createVFConvert(llvm::Value *v, VFCvtKind kind, bool isSigned,
                               llvm::Type *toTy);
  void liftVFBinary(VFOp op);
  void liftVFUnary(bool isClass);
  void liftVFMulAdd(VFMacOp op);
  void liftVFCompare(llvm::CmpInst::Predicate pred);
  void liftVFMvFS();
  // fmt16 is the format of a 16-bit FP side: BFloat for Zvfbfmin
  void liftVFCvt(VFCvtKind kind, bool isSigned, int widthChange,
                 FPFormat fmt16 = FPFormat::IEEE);
  void liftVFWidenBinary(VFOp op, bool wideVs2);
  // narrow is the format of the SEW-bit operands: BFloat for Zvfbfwma
  void liftVFWidenMulAdd(VFMacOp op, FPFormat narrow = FPFormat::IEEE);
  void liftVFReduce(VFRedOp op, bool widen);
  void liftVFMvVF();
  void liftVFMvSF();
  void liftVFMerge();

  // moving vector arguments and return values between LLVM values and RVV
  // register groups; see backend_tv/abi.h. the names are from the lifted
  // function's point of view: at a call site the roles swap, and
  // readVectorRet() reads an outgoing argument while writeVectorArg()
  // installs the callee's return value
  llvm::Value *vectorElts(llvm::Value *v);
  llvm::Value *vectorFromElts(llvm::Value *v, llvm::VectorType *ty);
  void writeVectorArg(llvm::Value *arg, const ArgLoc &loc);
  llvm::Value *readVectorRet(llvm::VectorType *ty, const ArgLoc &loc);

public:
  riscv2llvm(llvm::Function *srcFn, std::unique_ptr<llvm::MemoryBuffer> MB,
             std::unordered_map<unsigned, llvm::Instruction *> &lineMap,
             std::ostream *out, llvm::TargetMachine &TM, LiftOptions options);
};

} // end namespace lifter
