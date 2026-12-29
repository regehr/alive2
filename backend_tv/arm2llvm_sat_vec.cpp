#include "backend_tv/arm2llvm.h"

#include "Target/AArch64/MCTargetDesc/AArch64MCAsmInfo.h"

using namespace lifter;
using namespace llvm;

// AdvSIMD saturating and rounding integer instructions. Each one follows
// the Arm pseudocode, which computes on unbounded integers: we widen the
// lanes far enough that no intermediate value can wrap, then clamp
// (SatQ) or truncate. FPSR.QC is not modeled; see the comment above
// lift_mrs().

namespace {

enum class SatOp {
  // lift_sat_unary
  SQABS,
  SQNEG,
  SUQADD,
  USQADD,
  // lift_sat_narrow
  SQXTUN,
  SQSHRN,
  UQSHRN,
  SQRSHRN,
  UQRSHRN,
  SQSHRUN,
  SQRSHRUN,
  // lift_sat_shift_imm
  SQSHL_IMM,
  UQSHL_IMM,
  SQSHLU,
  SRSHR,
  URSHR,
  SRSRA,
  URSRA,
  // lift_sat_shift_reg
  SQSHL,
  UQSHL,
  SQRSHL,
  UQRSHL,
  SRSHL,
  URSHL,
  // lift_sqdmulh
  SQDMULH,
  SQRDMULH,
  // lift_sqdmull
  SQDMULL,
  SQDMLAL,
  SQDMLSL,
  // lift_sqrdmlah
  SQRDMLAH,
  SQRDMLSH,
};

// numElts and eltSize give the arrangement in the opcode's name: the
// result for the narrowing instructions (SQSHRNv16i8_shift: 16 x i8,
// whose upper half it writes), the sources for SQDMULL and friends
// (SQDMULLv8i16_v4i32: 8 x i16, whose upper half it reads), and the one
// lane for the rest. a scalar form has one lane: SQSHLb is 1 x i8, and
// SQDMULLv1i32_indexed, which writes an S register from H sources, is
// 1 x i16. indexed forms take Vm's operand from a lane of a 128-bit
// register
struct SatInfo {
  unsigned opcode;
  SatOp op;
  unsigned numElts;
  unsigned eltSize;
  bool indexed;
};

const SatInfo satInfos[] = {
    {AArch64::SQABSv16i8, SatOp::SQABS, 16, 8, false},
    {AArch64::SQABSv1i16, SatOp::SQABS, 1, 16, false},
    {AArch64::SQABSv1i32, SatOp::SQABS, 1, 32, false},
    {AArch64::SQABSv1i64, SatOp::SQABS, 1, 64, false},
    {AArch64::SQABSv1i8, SatOp::SQABS, 1, 8, false},
    {AArch64::SQABSv2i32, SatOp::SQABS, 2, 32, false},
    {AArch64::SQABSv2i64, SatOp::SQABS, 2, 64, false},
    {AArch64::SQABSv4i16, SatOp::SQABS, 4, 16, false},
    {AArch64::SQABSv4i32, SatOp::SQABS, 4, 32, false},
    {AArch64::SQABSv8i16, SatOp::SQABS, 8, 16, false},
    {AArch64::SQABSv8i8, SatOp::SQABS, 8, 8, false},
    {AArch64::SQNEGv16i8, SatOp::SQNEG, 16, 8, false},
    {AArch64::SQNEGv1i16, SatOp::SQNEG, 1, 16, false},
    {AArch64::SQNEGv1i32, SatOp::SQNEG, 1, 32, false},
    {AArch64::SQNEGv1i64, SatOp::SQNEG, 1, 64, false},
    {AArch64::SQNEGv1i8, SatOp::SQNEG, 1, 8, false},
    {AArch64::SQNEGv2i32, SatOp::SQNEG, 2, 32, false},
    {AArch64::SQNEGv2i64, SatOp::SQNEG, 2, 64, false},
    {AArch64::SQNEGv4i16, SatOp::SQNEG, 4, 16, false},
    {AArch64::SQNEGv4i32, SatOp::SQNEG, 4, 32, false},
    {AArch64::SQNEGv8i16, SatOp::SQNEG, 8, 16, false},
    {AArch64::SQNEGv8i8, SatOp::SQNEG, 8, 8, false},
    {AArch64::SUQADDv16i8, SatOp::SUQADD, 16, 8, false},
    {AArch64::SUQADDv1i16, SatOp::SUQADD, 1, 16, false},
    {AArch64::SUQADDv1i32, SatOp::SUQADD, 1, 32, false},
    {AArch64::SUQADDv1i64, SatOp::SUQADD, 1, 64, false},
    {AArch64::SUQADDv1i8, SatOp::SUQADD, 1, 8, false},
    {AArch64::SUQADDv2i32, SatOp::SUQADD, 2, 32, false},
    {AArch64::SUQADDv2i64, SatOp::SUQADD, 2, 64, false},
    {AArch64::SUQADDv4i16, SatOp::SUQADD, 4, 16, false},
    {AArch64::SUQADDv4i32, SatOp::SUQADD, 4, 32, false},
    {AArch64::SUQADDv8i16, SatOp::SUQADD, 8, 16, false},
    {AArch64::SUQADDv8i8, SatOp::SUQADD, 8, 8, false},
    {AArch64::USQADDv16i8, SatOp::USQADD, 16, 8, false},
    {AArch64::USQADDv1i16, SatOp::USQADD, 1, 16, false},
    {AArch64::USQADDv1i32, SatOp::USQADD, 1, 32, false},
    {AArch64::USQADDv1i64, SatOp::USQADD, 1, 64, false},
    {AArch64::USQADDv1i8, SatOp::USQADD, 1, 8, false},
    {AArch64::USQADDv2i32, SatOp::USQADD, 2, 32, false},
    {AArch64::USQADDv2i64, SatOp::USQADD, 2, 64, false},
    {AArch64::USQADDv4i16, SatOp::USQADD, 4, 16, false},
    {AArch64::USQADDv4i32, SatOp::USQADD, 4, 32, false},
    {AArch64::USQADDv8i16, SatOp::USQADD, 8, 16, false},
    {AArch64::USQADDv8i8, SatOp::USQADD, 8, 8, false},
    {AArch64::SQRSHRNb, SatOp::SQRSHRN, 1, 8, false},
    {AArch64::SQRSHRNh, SatOp::SQRSHRN, 1, 16, false},
    {AArch64::SQRSHRNs, SatOp::SQRSHRN, 1, 32, false},
    {AArch64::SQRSHRNv16i8_shift, SatOp::SQRSHRN, 16, 8, false},
    {AArch64::SQRSHRNv2i32_shift, SatOp::SQRSHRN, 2, 32, false},
    {AArch64::SQRSHRNv4i16_shift, SatOp::SQRSHRN, 4, 16, false},
    {AArch64::SQRSHRNv4i32_shift, SatOp::SQRSHRN, 4, 32, false},
    {AArch64::SQRSHRNv8i16_shift, SatOp::SQRSHRN, 8, 16, false},
    {AArch64::SQRSHRNv8i8_shift, SatOp::SQRSHRN, 8, 8, false},
    {AArch64::SQRSHRUNb, SatOp::SQRSHRUN, 1, 8, false},
    {AArch64::SQRSHRUNh, SatOp::SQRSHRUN, 1, 16, false},
    {AArch64::SQRSHRUNs, SatOp::SQRSHRUN, 1, 32, false},
    {AArch64::SQRSHRUNv16i8_shift, SatOp::SQRSHRUN, 16, 8, false},
    {AArch64::SQRSHRUNv2i32_shift, SatOp::SQRSHRUN, 2, 32, false},
    {AArch64::SQRSHRUNv4i16_shift, SatOp::SQRSHRUN, 4, 16, false},
    {AArch64::SQRSHRUNv4i32_shift, SatOp::SQRSHRUN, 4, 32, false},
    {AArch64::SQRSHRUNv8i16_shift, SatOp::SQRSHRUN, 8, 16, false},
    {AArch64::SQRSHRUNv8i8_shift, SatOp::SQRSHRUN, 8, 8, false},
    {AArch64::SQSHRNb, SatOp::SQSHRN, 1, 8, false},
    {AArch64::SQSHRNh, SatOp::SQSHRN, 1, 16, false},
    {AArch64::SQSHRNs, SatOp::SQSHRN, 1, 32, false},
    {AArch64::SQSHRNv16i8_shift, SatOp::SQSHRN, 16, 8, false},
    {AArch64::SQSHRNv2i32_shift, SatOp::SQSHRN, 2, 32, false},
    {AArch64::SQSHRNv4i16_shift, SatOp::SQSHRN, 4, 16, false},
    {AArch64::SQSHRNv4i32_shift, SatOp::SQSHRN, 4, 32, false},
    {AArch64::SQSHRNv8i16_shift, SatOp::SQSHRN, 8, 16, false},
    {AArch64::SQSHRNv8i8_shift, SatOp::SQSHRN, 8, 8, false},
    {AArch64::SQSHRUNb, SatOp::SQSHRUN, 1, 8, false},
    {AArch64::SQSHRUNh, SatOp::SQSHRUN, 1, 16, false},
    {AArch64::SQSHRUNs, SatOp::SQSHRUN, 1, 32, false},
    {AArch64::SQSHRUNv16i8_shift, SatOp::SQSHRUN, 16, 8, false},
    {AArch64::SQSHRUNv2i32_shift, SatOp::SQSHRUN, 2, 32, false},
    {AArch64::SQSHRUNv4i16_shift, SatOp::SQSHRUN, 4, 16, false},
    {AArch64::SQSHRUNv4i32_shift, SatOp::SQSHRUN, 4, 32, false},
    {AArch64::SQSHRUNv8i16_shift, SatOp::SQSHRUN, 8, 16, false},
    {AArch64::SQSHRUNv8i8_shift, SatOp::SQSHRUN, 8, 8, false},
    {AArch64::SQXTUNv16i8, SatOp::SQXTUN, 16, 8, false},
    {AArch64::SQXTUNv1i16, SatOp::SQXTUN, 1, 16, false},
    {AArch64::SQXTUNv1i32, SatOp::SQXTUN, 1, 32, false},
    {AArch64::SQXTUNv1i8, SatOp::SQXTUN, 1, 8, false},
    {AArch64::SQXTUNv2i32, SatOp::SQXTUN, 2, 32, false},
    {AArch64::SQXTUNv4i16, SatOp::SQXTUN, 4, 16, false},
    {AArch64::SQXTUNv4i32, SatOp::SQXTUN, 4, 32, false},
    {AArch64::SQXTUNv8i16, SatOp::SQXTUN, 8, 16, false},
    {AArch64::SQXTUNv8i8, SatOp::SQXTUN, 8, 8, false},
    {AArch64::UQRSHRNb, SatOp::UQRSHRN, 1, 8, false},
    {AArch64::UQRSHRNh, SatOp::UQRSHRN, 1, 16, false},
    {AArch64::UQRSHRNs, SatOp::UQRSHRN, 1, 32, false},
    {AArch64::UQRSHRNv16i8_shift, SatOp::UQRSHRN, 16, 8, false},
    {AArch64::UQRSHRNv2i32_shift, SatOp::UQRSHRN, 2, 32, false},
    {AArch64::UQRSHRNv4i16_shift, SatOp::UQRSHRN, 4, 16, false},
    {AArch64::UQRSHRNv4i32_shift, SatOp::UQRSHRN, 4, 32, false},
    {AArch64::UQRSHRNv8i16_shift, SatOp::UQRSHRN, 8, 16, false},
    {AArch64::UQRSHRNv8i8_shift, SatOp::UQRSHRN, 8, 8, false},
    {AArch64::UQSHRNb, SatOp::UQSHRN, 1, 8, false},
    {AArch64::UQSHRNh, SatOp::UQSHRN, 1, 16, false},
    {AArch64::UQSHRNs, SatOp::UQSHRN, 1, 32, false},
    {AArch64::UQSHRNv16i8_shift, SatOp::UQSHRN, 16, 8, false},
    {AArch64::UQSHRNv2i32_shift, SatOp::UQSHRN, 2, 32, false},
    {AArch64::UQSHRNv4i16_shift, SatOp::UQSHRN, 4, 16, false},
    {AArch64::UQSHRNv4i32_shift, SatOp::UQSHRN, 4, 32, false},
    {AArch64::UQSHRNv8i16_shift, SatOp::UQSHRN, 8, 16, false},
    {AArch64::UQSHRNv8i8_shift, SatOp::UQSHRN, 8, 8, false},
    {AArch64::SQSHLUb, SatOp::SQSHLU, 1, 8, false},
    {AArch64::SQSHLUd, SatOp::SQSHLU, 1, 64, false},
    {AArch64::SQSHLUh, SatOp::SQSHLU, 1, 16, false},
    {AArch64::SQSHLUs, SatOp::SQSHLU, 1, 32, false},
    {AArch64::SQSHLUv16i8_shift, SatOp::SQSHLU, 16, 8, false},
    {AArch64::SQSHLUv2i32_shift, SatOp::SQSHLU, 2, 32, false},
    {AArch64::SQSHLUv2i64_shift, SatOp::SQSHLU, 2, 64, false},
    {AArch64::SQSHLUv4i16_shift, SatOp::SQSHLU, 4, 16, false},
    {AArch64::SQSHLUv4i32_shift, SatOp::SQSHLU, 4, 32, false},
    {AArch64::SQSHLUv8i16_shift, SatOp::SQSHLU, 8, 16, false},
    {AArch64::SQSHLUv8i8_shift, SatOp::SQSHLU, 8, 8, false},
    {AArch64::SQSHLb, SatOp::SQSHL_IMM, 1, 8, false},
    {AArch64::SQSHLd, SatOp::SQSHL_IMM, 1, 64, false},
    {AArch64::SQSHLh, SatOp::SQSHL_IMM, 1, 16, false},
    {AArch64::SQSHLs, SatOp::SQSHL_IMM, 1, 32, false},
    {AArch64::SQSHLv16i8_shift, SatOp::SQSHL_IMM, 16, 8, false},
    {AArch64::SQSHLv2i32_shift, SatOp::SQSHL_IMM, 2, 32, false},
    {AArch64::SQSHLv2i64_shift, SatOp::SQSHL_IMM, 2, 64, false},
    {AArch64::SQSHLv4i16_shift, SatOp::SQSHL_IMM, 4, 16, false},
    {AArch64::SQSHLv4i32_shift, SatOp::SQSHL_IMM, 4, 32, false},
    {AArch64::SQSHLv8i16_shift, SatOp::SQSHL_IMM, 8, 16, false},
    {AArch64::SQSHLv8i8_shift, SatOp::SQSHL_IMM, 8, 8, false},
    {AArch64::SRSHRd, SatOp::SRSHR, 1, 64, false},
    {AArch64::SRSHRv16i8_shift, SatOp::SRSHR, 16, 8, false},
    {AArch64::SRSHRv2i32_shift, SatOp::SRSHR, 2, 32, false},
    {AArch64::SRSHRv2i64_shift, SatOp::SRSHR, 2, 64, false},
    {AArch64::SRSHRv4i16_shift, SatOp::SRSHR, 4, 16, false},
    {AArch64::SRSHRv4i32_shift, SatOp::SRSHR, 4, 32, false},
    {AArch64::SRSHRv8i16_shift, SatOp::SRSHR, 8, 16, false},
    {AArch64::SRSHRv8i8_shift, SatOp::SRSHR, 8, 8, false},
    {AArch64::SRSRAd, SatOp::SRSRA, 1, 64, false},
    {AArch64::SRSRAv16i8_shift, SatOp::SRSRA, 16, 8, false},
    {AArch64::SRSRAv2i32_shift, SatOp::SRSRA, 2, 32, false},
    {AArch64::SRSRAv2i64_shift, SatOp::SRSRA, 2, 64, false},
    {AArch64::SRSRAv4i16_shift, SatOp::SRSRA, 4, 16, false},
    {AArch64::SRSRAv4i32_shift, SatOp::SRSRA, 4, 32, false},
    {AArch64::SRSRAv8i16_shift, SatOp::SRSRA, 8, 16, false},
    {AArch64::SRSRAv8i8_shift, SatOp::SRSRA, 8, 8, false},
    {AArch64::UQSHLb, SatOp::UQSHL_IMM, 1, 8, false},
    {AArch64::UQSHLd, SatOp::UQSHL_IMM, 1, 64, false},
    {AArch64::UQSHLh, SatOp::UQSHL_IMM, 1, 16, false},
    {AArch64::UQSHLs, SatOp::UQSHL_IMM, 1, 32, false},
    {AArch64::UQSHLv16i8_shift, SatOp::UQSHL_IMM, 16, 8, false},
    {AArch64::UQSHLv2i32_shift, SatOp::UQSHL_IMM, 2, 32, false},
    {AArch64::UQSHLv2i64_shift, SatOp::UQSHL_IMM, 2, 64, false},
    {AArch64::UQSHLv4i16_shift, SatOp::UQSHL_IMM, 4, 16, false},
    {AArch64::UQSHLv4i32_shift, SatOp::UQSHL_IMM, 4, 32, false},
    {AArch64::UQSHLv8i16_shift, SatOp::UQSHL_IMM, 8, 16, false},
    {AArch64::UQSHLv8i8_shift, SatOp::UQSHL_IMM, 8, 8, false},
    {AArch64::URSHRd, SatOp::URSHR, 1, 64, false},
    {AArch64::URSHRv16i8_shift, SatOp::URSHR, 16, 8, false},
    {AArch64::URSHRv2i32_shift, SatOp::URSHR, 2, 32, false},
    {AArch64::URSHRv2i64_shift, SatOp::URSHR, 2, 64, false},
    {AArch64::URSHRv4i16_shift, SatOp::URSHR, 4, 16, false},
    {AArch64::URSHRv4i32_shift, SatOp::URSHR, 4, 32, false},
    {AArch64::URSHRv8i16_shift, SatOp::URSHR, 8, 16, false},
    {AArch64::URSHRv8i8_shift, SatOp::URSHR, 8, 8, false},
    {AArch64::URSRAd, SatOp::URSRA, 1, 64, false},
    {AArch64::URSRAv16i8_shift, SatOp::URSRA, 16, 8, false},
    {AArch64::URSRAv2i32_shift, SatOp::URSRA, 2, 32, false},
    {AArch64::URSRAv2i64_shift, SatOp::URSRA, 2, 64, false},
    {AArch64::URSRAv4i16_shift, SatOp::URSRA, 4, 16, false},
    {AArch64::URSRAv4i32_shift, SatOp::URSRA, 4, 32, false},
    {AArch64::URSRAv8i16_shift, SatOp::URSRA, 8, 16, false},
    {AArch64::URSRAv8i8_shift, SatOp::URSRA, 8, 8, false},
    {AArch64::SQRSHLv16i8, SatOp::SQRSHL, 16, 8, false},
    {AArch64::SQRSHLv1i16, SatOp::SQRSHL, 1, 16, false},
    {AArch64::SQRSHLv1i32, SatOp::SQRSHL, 1, 32, false},
    {AArch64::SQRSHLv1i64, SatOp::SQRSHL, 1, 64, false},
    {AArch64::SQRSHLv1i8, SatOp::SQRSHL, 1, 8, false},
    {AArch64::SQRSHLv2i32, SatOp::SQRSHL, 2, 32, false},
    {AArch64::SQRSHLv2i64, SatOp::SQRSHL, 2, 64, false},
    {AArch64::SQRSHLv4i16, SatOp::SQRSHL, 4, 16, false},
    {AArch64::SQRSHLv4i32, SatOp::SQRSHL, 4, 32, false},
    {AArch64::SQRSHLv8i16, SatOp::SQRSHL, 8, 16, false},
    {AArch64::SQRSHLv8i8, SatOp::SQRSHL, 8, 8, false},
    {AArch64::SQSHLv16i8, SatOp::SQSHL, 16, 8, false},
    {AArch64::SQSHLv1i16, SatOp::SQSHL, 1, 16, false},
    {AArch64::SQSHLv1i32, SatOp::SQSHL, 1, 32, false},
    {AArch64::SQSHLv1i64, SatOp::SQSHL, 1, 64, false},
    {AArch64::SQSHLv1i8, SatOp::SQSHL, 1, 8, false},
    {AArch64::SQSHLv2i32, SatOp::SQSHL, 2, 32, false},
    {AArch64::SQSHLv2i64, SatOp::SQSHL, 2, 64, false},
    {AArch64::SQSHLv4i16, SatOp::SQSHL, 4, 16, false},
    {AArch64::SQSHLv4i32, SatOp::SQSHL, 4, 32, false},
    {AArch64::SQSHLv8i16, SatOp::SQSHL, 8, 16, false},
    {AArch64::SQSHLv8i8, SatOp::SQSHL, 8, 8, false},
    {AArch64::SRSHLv16i8, SatOp::SRSHL, 16, 8, false},
    {AArch64::SRSHLv1i64, SatOp::SRSHL, 1, 64, false},
    {AArch64::SRSHLv2i32, SatOp::SRSHL, 2, 32, false},
    {AArch64::SRSHLv2i64, SatOp::SRSHL, 2, 64, false},
    {AArch64::SRSHLv4i16, SatOp::SRSHL, 4, 16, false},
    {AArch64::SRSHLv4i32, SatOp::SRSHL, 4, 32, false},
    {AArch64::SRSHLv8i16, SatOp::SRSHL, 8, 16, false},
    {AArch64::SRSHLv8i8, SatOp::SRSHL, 8, 8, false},
    {AArch64::UQRSHLv16i8, SatOp::UQRSHL, 16, 8, false},
    {AArch64::UQRSHLv1i16, SatOp::UQRSHL, 1, 16, false},
    {AArch64::UQRSHLv1i32, SatOp::UQRSHL, 1, 32, false},
    {AArch64::UQRSHLv1i64, SatOp::UQRSHL, 1, 64, false},
    {AArch64::UQRSHLv1i8, SatOp::UQRSHL, 1, 8, false},
    {AArch64::UQRSHLv2i32, SatOp::UQRSHL, 2, 32, false},
    {AArch64::UQRSHLv2i64, SatOp::UQRSHL, 2, 64, false},
    {AArch64::UQRSHLv4i16, SatOp::UQRSHL, 4, 16, false},
    {AArch64::UQRSHLv4i32, SatOp::UQRSHL, 4, 32, false},
    {AArch64::UQRSHLv8i16, SatOp::UQRSHL, 8, 16, false},
    {AArch64::UQRSHLv8i8, SatOp::UQRSHL, 8, 8, false},
    {AArch64::UQSHLv16i8, SatOp::UQSHL, 16, 8, false},
    {AArch64::UQSHLv1i16, SatOp::UQSHL, 1, 16, false},
    {AArch64::UQSHLv1i32, SatOp::UQSHL, 1, 32, false},
    {AArch64::UQSHLv1i64, SatOp::UQSHL, 1, 64, false},
    {AArch64::UQSHLv1i8, SatOp::UQSHL, 1, 8, false},
    {AArch64::UQSHLv2i32, SatOp::UQSHL, 2, 32, false},
    {AArch64::UQSHLv2i64, SatOp::UQSHL, 2, 64, false},
    {AArch64::UQSHLv4i16, SatOp::UQSHL, 4, 16, false},
    {AArch64::UQSHLv4i32, SatOp::UQSHL, 4, 32, false},
    {AArch64::UQSHLv8i16, SatOp::UQSHL, 8, 16, false},
    {AArch64::UQSHLv8i8, SatOp::UQSHL, 8, 8, false},
    {AArch64::URSHLv16i8, SatOp::URSHL, 16, 8, false},
    {AArch64::URSHLv1i64, SatOp::URSHL, 1, 64, false},
    {AArch64::URSHLv2i32, SatOp::URSHL, 2, 32, false},
    {AArch64::URSHLv2i64, SatOp::URSHL, 2, 64, false},
    {AArch64::URSHLv4i16, SatOp::URSHL, 4, 16, false},
    {AArch64::URSHLv4i32, SatOp::URSHL, 4, 32, false},
    {AArch64::URSHLv8i16, SatOp::URSHL, 8, 16, false},
    {AArch64::URSHLv8i8, SatOp::URSHL, 8, 8, false},
    {AArch64::SQDMULHv1i16, SatOp::SQDMULH, 1, 16, false},
    {AArch64::SQDMULHv1i16_indexed, SatOp::SQDMULH, 1, 16, true},
    {AArch64::SQDMULHv1i32, SatOp::SQDMULH, 1, 32, false},
    {AArch64::SQDMULHv1i32_indexed, SatOp::SQDMULH, 1, 32, true},
    {AArch64::SQDMULHv2i32, SatOp::SQDMULH, 2, 32, false},
    {AArch64::SQDMULHv2i32_indexed, SatOp::SQDMULH, 2, 32, true},
    {AArch64::SQDMULHv4i16, SatOp::SQDMULH, 4, 16, false},
    {AArch64::SQDMULHv4i16_indexed, SatOp::SQDMULH, 4, 16, true},
    {AArch64::SQDMULHv4i32, SatOp::SQDMULH, 4, 32, false},
    {AArch64::SQDMULHv4i32_indexed, SatOp::SQDMULH, 4, 32, true},
    {AArch64::SQDMULHv8i16, SatOp::SQDMULH, 8, 16, false},
    {AArch64::SQDMULHv8i16_indexed, SatOp::SQDMULH, 8, 16, true},
    {AArch64::SQRDMULHv1i16, SatOp::SQRDMULH, 1, 16, false},
    {AArch64::SQRDMULHv1i16_indexed, SatOp::SQRDMULH, 1, 16, true},
    {AArch64::SQRDMULHv1i32, SatOp::SQRDMULH, 1, 32, false},
    {AArch64::SQRDMULHv1i32_indexed, SatOp::SQRDMULH, 1, 32, true},
    {AArch64::SQRDMULHv2i32, SatOp::SQRDMULH, 2, 32, false},
    {AArch64::SQRDMULHv2i32_indexed, SatOp::SQRDMULH, 2, 32, true},
    {AArch64::SQRDMULHv4i16, SatOp::SQRDMULH, 4, 16, false},
    {AArch64::SQRDMULHv4i16_indexed, SatOp::SQRDMULH, 4, 16, true},
    {AArch64::SQRDMULHv4i32, SatOp::SQRDMULH, 4, 32, false},
    {AArch64::SQRDMULHv4i32_indexed, SatOp::SQRDMULH, 4, 32, true},
    {AArch64::SQRDMULHv8i16, SatOp::SQRDMULH, 8, 16, false},
    {AArch64::SQRDMULHv8i16_indexed, SatOp::SQRDMULH, 8, 16, true},
    {AArch64::SQDMLALi16, SatOp::SQDMLAL, 1, 16, false},
    {AArch64::SQDMLALi32, SatOp::SQDMLAL, 1, 32, false},
    {AArch64::SQDMLALv1i32_indexed, SatOp::SQDMLAL, 1, 16, true},
    {AArch64::SQDMLALv1i64_indexed, SatOp::SQDMLAL, 1, 32, true},
    {AArch64::SQDMLALv2i32_indexed, SatOp::SQDMLAL, 2, 32, true},
    {AArch64::SQDMLALv2i32_v2i64, SatOp::SQDMLAL, 2, 32, false},
    {AArch64::SQDMLALv4i16_indexed, SatOp::SQDMLAL, 4, 16, true},
    {AArch64::SQDMLALv4i16_v4i32, SatOp::SQDMLAL, 4, 16, false},
    {AArch64::SQDMLALv4i32_indexed, SatOp::SQDMLAL, 4, 32, true},
    {AArch64::SQDMLALv4i32_v2i64, SatOp::SQDMLAL, 4, 32, false},
    {AArch64::SQDMLALv8i16_indexed, SatOp::SQDMLAL, 8, 16, true},
    {AArch64::SQDMLALv8i16_v4i32, SatOp::SQDMLAL, 8, 16, false},
    {AArch64::SQDMLSLi16, SatOp::SQDMLSL, 1, 16, false},
    {AArch64::SQDMLSLi32, SatOp::SQDMLSL, 1, 32, false},
    {AArch64::SQDMLSLv1i32_indexed, SatOp::SQDMLSL, 1, 16, true},
    {AArch64::SQDMLSLv1i64_indexed, SatOp::SQDMLSL, 1, 32, true},
    {AArch64::SQDMLSLv2i32_indexed, SatOp::SQDMLSL, 2, 32, true},
    {AArch64::SQDMLSLv2i32_v2i64, SatOp::SQDMLSL, 2, 32, false},
    {AArch64::SQDMLSLv4i16_indexed, SatOp::SQDMLSL, 4, 16, true},
    {AArch64::SQDMLSLv4i16_v4i32, SatOp::SQDMLSL, 4, 16, false},
    {AArch64::SQDMLSLv4i32_indexed, SatOp::SQDMLSL, 4, 32, true},
    {AArch64::SQDMLSLv4i32_v2i64, SatOp::SQDMLSL, 4, 32, false},
    {AArch64::SQDMLSLv8i16_indexed, SatOp::SQDMLSL, 8, 16, true},
    {AArch64::SQDMLSLv8i16_v4i32, SatOp::SQDMLSL, 8, 16, false},
    {AArch64::SQDMULLi16, SatOp::SQDMULL, 1, 16, false},
    {AArch64::SQDMULLi32, SatOp::SQDMULL, 1, 32, false},
    {AArch64::SQDMULLv1i32_indexed, SatOp::SQDMULL, 1, 16, true},
    {AArch64::SQDMULLv1i64_indexed, SatOp::SQDMULL, 1, 32, true},
    {AArch64::SQDMULLv2i32_indexed, SatOp::SQDMULL, 2, 32, true},
    {AArch64::SQDMULLv2i32_v2i64, SatOp::SQDMULL, 2, 32, false},
    {AArch64::SQDMULLv4i16_indexed, SatOp::SQDMULL, 4, 16, true},
    {AArch64::SQDMULLv4i16_v4i32, SatOp::SQDMULL, 4, 16, false},
    {AArch64::SQDMULLv4i32_indexed, SatOp::SQDMULL, 4, 32, true},
    {AArch64::SQDMULLv4i32_v2i64, SatOp::SQDMULL, 4, 32, false},
    {AArch64::SQDMULLv8i16_indexed, SatOp::SQDMULL, 8, 16, true},
    {AArch64::SQDMULLv8i16_v4i32, SatOp::SQDMULL, 8, 16, false},
    {AArch64::SQRDMLAHv1i16, SatOp::SQRDMLAH, 1, 16, false},
    {AArch64::SQRDMLAHv1i16_indexed, SatOp::SQRDMLAH, 1, 16, true},
    {AArch64::SQRDMLAHv1i32, SatOp::SQRDMLAH, 1, 32, false},
    {AArch64::SQRDMLAHv1i32_indexed, SatOp::SQRDMLAH, 1, 32, true},
    {AArch64::SQRDMLAHv2i32, SatOp::SQRDMLAH, 2, 32, false},
    {AArch64::SQRDMLAHv2i32_indexed, SatOp::SQRDMLAH, 2, 32, true},
    {AArch64::SQRDMLAHv4i16, SatOp::SQRDMLAH, 4, 16, false},
    {AArch64::SQRDMLAHv4i16_indexed, SatOp::SQRDMLAH, 4, 16, true},
    {AArch64::SQRDMLAHv4i32, SatOp::SQRDMLAH, 4, 32, false},
    {AArch64::SQRDMLAHv4i32_indexed, SatOp::SQRDMLAH, 4, 32, true},
    {AArch64::SQRDMLAHv8i16, SatOp::SQRDMLAH, 8, 16, false},
    {AArch64::SQRDMLAHv8i16_indexed, SatOp::SQRDMLAH, 8, 16, true},
    {AArch64::SQRDMLSHv1i16, SatOp::SQRDMLSH, 1, 16, false},
    {AArch64::SQRDMLSHv1i16_indexed, SatOp::SQRDMLSH, 1, 16, true},
    {AArch64::SQRDMLSHv1i32, SatOp::SQRDMLSH, 1, 32, false},
    {AArch64::SQRDMLSHv1i32_indexed, SatOp::SQRDMLSH, 1, 32, true},
    {AArch64::SQRDMLSHv2i32, SatOp::SQRDMLSH, 2, 32, false},
    {AArch64::SQRDMLSHv2i32_indexed, SatOp::SQRDMLSH, 2, 32, true},
    {AArch64::SQRDMLSHv4i16, SatOp::SQRDMLSH, 4, 16, false},
    {AArch64::SQRDMLSHv4i16_indexed, SatOp::SQRDMLSH, 4, 16, true},
    {AArch64::SQRDMLSHv4i32, SatOp::SQRDMLSH, 4, 32, false},
    {AArch64::SQRDMLSHv4i32_indexed, SatOp::SQRDMLSH, 4, 32, true},
    {AArch64::SQRDMLSHv8i16, SatOp::SQRDMLSH, 8, 16, false},
    {AArch64::SQRDMLSHv8i16_indexed, SatOp::SQRDMLSH, 8, 16, true},
};

const SatInfo &getSatInfo(unsigned opcode) {
  return lookupOpcode(satInfos, opcode);
}

} // namespace

// clamp each lane of v, read as a signed integer, to the signed or
// unsigned range of eltSize bits (SignedSatQ/UnsignedSatQ), and narrow it
Value *arm2llvm::satToWidth(Value *v, unsigned eltSize, bool toUnsigned) {
  auto vTy = cast<VectorType>(v->getType());
  unsigned numElts = cast<FixedVectorType>(vTy)->getNumElements();
  unsigned W = vTy->getScalarSizeInBits();
  assert(W > eltSize + 1);
  uint64_t hi = toUnsigned ? (eltSize == 64 ? ~0ULL : (1ULL << eltSize) - 1)
                           : (1ULL << (eltSize - 1)) - 1;
  uint64_t lo = toUnsigned ? 0 : -(1ULL << (eltSize - 1));
  auto clamped = createSMax(createSMin(v, getElemSplat(numElts, W, hi)),
                            getElemSplat(numElts, W, lo, /*isSigned=*/true));
  return createTrunc(clamped, getVecTy(eltSize, numElts));
}

// RShr() from the Arm pseudocode on lanes wide enough that adding the
// rounding constant can't wrap. shift is a lane-wise amount (a vector of
// v's type), at least 1 and less than the lane width
Value *arm2llvm::satRShr(Value *v, Value *shift, bool round, bool isSigned) {
  if (round) {
    auto one = ConstantInt::get(v->getType(), 1);
    v = createAdd(v, createRawShl(one, createSub(shift, one)));
  }
  return isSigned ? createRawAShr(v, shift) : createRawLShr(v, shift);
}

// lane idx of the 128-bit register in operand opIdx, in every one of
// numElts lanes: the by-element operand of the _indexed forms
Value *arm2llvm::readSatIndexed(int opIdx, unsigned eltSize, unsigned numElts,
                                unsigned laneIdx) {
  auto vm = readFromVecOperand(opIdx, eltSize, 128 / eltSize);
  auto elt = createExtractElement(vm, laneIdx);
  Value *res = getUndefVec(numElts, eltSize);
  for (unsigned i = 0; i < numElts; ++i)
    res = createInsertElement(res, elt, i);
  return res;
}

// 2 * a * b on lanes of W bits. the product of two eltSize-bit signed
// lanes always fits in 2*eltSize bits, so we multiply at that width,
// which is much cheaper for the solver, and widen only to double it
Value *arm2llvm::satDoubledProduct(Value *a, Value *b, unsigned W) {
  auto vTy = cast<FixedVectorType>(a->getType());
  unsigned eltSize = vTy->getScalarSizeInBits();
  unsigned numElts = vTy->getNumElements();
  assert(W > 2 * eltSize);
  auto mulTy = getVecTy(2 * eltSize, numElts);
  auto product = createMul(createSExt(a, mulTy), createSExt(b, mulTy));
  auto wide = createSExt(product, getVecTy(W, numElts));
  return createAdd(wide, wide);
}

// SQABS, SQNEG: saturating absolute value and negation.
// SUQADD: signed Vd plus unsigned Vn, saturated to signed.
// USQADD: unsigned Vd plus signed Vn, saturated to unsigned.
// all have a scalar form (v1iN) that writes one lane
void arm2llvm::lift_sat_unary(unsigned opcode) {
  auto &info = getSatInfo(opcode);
  unsigned numElts = info.numElts, eltSize = info.eltSize;
  unsigned W = eltSize + 2;
  auto wideTy = getVecTy(W, numElts);
  Value *res;
  switch (info.op) {
  case SatOp::SQABS:
  case SatOp::SQNEG: {
    auto x = createSExt(readFromVecOperand(1, eltSize, numElts), wideTy);
    auto zero = Constant::getNullValue(wideTy);
    Value *wide = createSub(zero, x);
    if (info.op == SatOp::SQABS)
      wide = createSelect(createICmp(ICmpInst::ICMP_SLT, x, zero), wide, x);
    res = satToWidth(wide, eltSize, /*toUnsigned=*/false);
    break;
  }
  case SatOp::SUQADD:
  case SatOp::USQADD: {
    bool isSUQADD = info.op == SatOp::SUQADD;
    auto d = readFromVecOperand(1, eltSize, numElts);
    auto n = readFromVecOperand(2, eltSize, numElts);
    // SUQADD: UInt(Vn) + SInt(Vd); USQADD: SInt(Vn) + UInt(Vd)
    auto wd = isSUQADD ? createSExt(d, wideTy) : createZExt(d, wideTy);
    auto wn = isSUQADD ? createZExt(n, wideTy) : createSExt(n, wideTy);
    res = satToWidth(createAdd(wd, wn), eltSize, /*toUnsigned=*/!isSUQADD);
    break;
  }
  default:
    llvm_unreachable("not a saturating unary op");
  }
  updateOutputReg(res);
}

// saturating narrows, with an optional right shift:
// SQXTUN (signed to unsigned, no shift), SQSHRN, UQSHRN, SQSHRUN, and the
// rounding SQRSHRN, UQRSHRN, SQRSHRUN. a 64-bit result arrangement (v8i8)
// writes the low 64 bits of Vd; a 128-bit one (v16i8, the "2" form)
// writes the high 64 bits and keeps the low ones
void arm2llvm::lift_sat_narrow(unsigned opcode) {
  auto &info = getSatInfo(opcode);
  unsigned numElts = info.numElts, eltSize = info.eltSize;
  bool srcSigned, toUnsigned, round, shifts = true;
  switch (info.op) {
  case SatOp::SQXTUN:
    srcSigned = true, toUnsigned = true, round = false, shifts = false;
    break;
  case SatOp::SQSHRN:
    srcSigned = true, toUnsigned = false, round = false;
    break;
  case SatOp::SQRSHRN:
    srcSigned = true, toUnsigned = false, round = true;
    break;
  case SatOp::UQSHRN:
    srcSigned = false, toUnsigned = true, round = false;
    break;
  case SatOp::UQRSHRN:
    srcSigned = false, toUnsigned = true, round = true;
    break;
  case SatOp::SQSHRUN:
    srcSigned = true, toUnsigned = true, round = false;
    break;
  case SatOp::SQRSHRUN:
    srcSigned = true, toUnsigned = true, round = true;
    break;
  default:
    llvm_unreachable("not a saturating narrow");
  }
  bool isUpper = numElts * eltSize == 128;
  unsigned lanes = isUpper ? numElts / 2 : numElts;
  int srcIdx = isUpper ? 2 : 1;
  unsigned W = 2 * eltSize + 2;
  auto wideTy = getVecTy(W, lanes);

  auto src = readFromVecOperand(srcIdx, 2 * eltSize, lanes);
  Value *x = srcSigned ? createSExt(src, wideTy) : createZExt(src, wideTy);
  if (shifts) {
    // the shift is 1 to eltSize
    auto shift = getImm(srcIdx + 1);
    assert(shift >= 1 && shift <= (int64_t)eltSize);
    x = satRShr(x, getElemSplat(lanes, W, shift), round, srcSigned);
  }
  Value *res = satToWidth(x, eltSize, toUnsigned);

  if (isUpper) {
    auto dest = readFromVecOperand(1, 64, 2);
    res = createInsertElement(dest, createBitCast(res, getIntTy(64)), 1);
  }
  updateOutputReg(res);
}

// shifts by an immediate:
// SQSHL, UQSHL, SQSHLU: saturating left shift by 0 to eltSize-1; SQSHLU
// takes signed lanes and saturates them to unsigned.
// SRSHR, URSHR: rounding right shift by 1 to eltSize.
// SRSRA, URSRA: the same, accumulated (modulo 2^eltSize) into Vd
void arm2llvm::lift_sat_shift_imm(unsigned opcode) {
  auto &info = getSatInfo(opcode);
  unsigned numElts = info.numElts, eltSize = info.eltSize;
  bool isSigned, saturating, toUnsigned = false, accumulate = false;
  switch (info.op) {
  case SatOp::SQSHL_IMM:
    isSigned = true, saturating = true;
    break;
  case SatOp::UQSHL_IMM:
    isSigned = false, saturating = true, toUnsigned = true;
    break;
  case SatOp::SQSHLU:
    isSigned = true, saturating = true, toUnsigned = true;
    break;
  case SatOp::SRSHR:
    isSigned = true, saturating = false;
    break;
  case SatOp::URSHR:
    isSigned = false, saturating = false;
    break;
  case SatOp::SRSRA:
    isSigned = true, saturating = false, accumulate = true;
    break;
  case SatOp::URSRA:
    isSigned = false, saturating = false, accumulate = true;
    break;
  default:
    llvm_unreachable("not a shift by immediate");
  }
  int srcIdx = accumulate ? 2 : 1;
  unsigned W = 2 * eltSize + 2;
  auto wideTy = getVecTy(W, numElts);
  auto src = readFromVecOperand(srcIdx, eltSize, numElts);
  Value *x = isSigned ? createSExt(src, wideTy) : createZExt(src, wideTy);
  auto shift = getImm(srcIdx + 1);

  Value *res;
  if (saturating) {
    assert(shift >= 0 && shift < (int64_t)eltSize);
    res = satToWidth(createRawShl(x, getElemSplat(numElts, W, shift)), eltSize,
                     toUnsigned);
  } else {
    assert(shift >= 1 && shift <= (int64_t)eltSize);
    x = satRShr(x, getElemSplat(numElts, W, shift), /*round=*/true, isSigned);
    res = createTrunc(x, getVecTy(eltSize, numElts));
    if (accumulate)
      res = createAdd(readFromVecOperand(1, eltSize, numElts), res);
  }
  updateOutputReg(res);
}

// shifts by a register: each lane shifts by the signed low byte of the
// matching lane of Vm, left if it is positive, right otherwise.
// SQSHL, UQSHL, SQRSHL, UQRSHL saturate; SRSHL, URSHL truncate.
// SQRSHL, UQRSHL, SRSHL, URSHL round right shifts
void arm2llvm::lift_sat_shift_reg(unsigned opcode) {
  auto &info = getSatInfo(opcode);
  unsigned numElts = info.numElts, eltSize = info.eltSize;
  bool isSigned, saturating, round;
  switch (info.op) {
  case SatOp::SQSHL:
    isSigned = true, saturating = true, round = false;
    break;
  case SatOp::UQSHL:
    isSigned = false, saturating = true, round = false;
    break;
  case SatOp::SQRSHL:
    isSigned = true, saturating = true, round = true;
    break;
  case SatOp::UQRSHL:
    isSigned = false, saturating = true, round = true;
    break;
  case SatOp::SRSHL:
    isSigned = true, saturating = false, round = true;
    break;
  case SatOp::URSHL:
    isSigned = false, saturating = false, round = true;
    break;
  default:
    llvm_unreachable("not a shift by register");
  }
  // ShiftSat() clamps the shift to +/-(eltSize+1), so a left-shifted lane
  // needs 2*eltSize+1 bits, plus a sign bit
  unsigned W = 2 * eltSize + 2;
  auto wideTy = getVecTy(W, numElts);
  auto src = readFromVecOperand(1, eltSize, numElts);
  Value *x = isSigned ? createSExt(src, wideTy) : createZExt(src, wideTy);
  auto vm = readFromVecOperand(2, eltSize, numElts);
  Value *shift = createSExt(createTrunc(vm, getVecTy(8, numElts)), wideTy);
  auto splat = [&](int64_t v) {
    return getElemSplat(numElts, W, v, /*isSigned=*/true);
  };
  shift = createSMax(createSMin(shift, splat(eltSize + 1)),
                     splat(-(int64_t)eltSize - 1));

  auto isLeft = createICmp(ICmpInst::ICMP_SGE, shift, splat(0));
  auto left = createRawShl(x, createSMax(shift, splat(0)));
  // a right shift is by 1 to eltSize+1
  auto rightAmt = createSMax(createSub(splat(0), shift), splat(1));
  auto right = satRShr(x, rightAmt, round, isSigned);
  Value *res = createSelect(isLeft, left, right);
  if (saturating)
    res = satToWidth(res, eltSize, /*toUnsigned=*/!isSigned);
  else
    res = createTrunc(res, getVecTy(eltSize, numElts));
  updateOutputReg(res);
}

// SQDMULH, SQRDMULH: the high half of twice the product, rounded for
// SQRDMULH, saturated. indexed forms take Vm's lane from operand 3
void arm2llvm::lift_sqdmulh(unsigned opcode) {
  auto &info = getSatInfo(opcode);
  unsigned numElts = info.numElts, eltSize = info.eltSize;
  assert(info.op == SatOp::SQDMULH || info.op == SatOp::SQRDMULH);
  bool round = info.op == SatOp::SQRDMULH;
  unsigned W = 2 * eltSize + 2;
  auto a = readFromVecOperand(1, eltSize, numElts);
  auto b = info.indexed ? readSatIndexed(2, eltSize, numElts, getImm(3))
                        : readFromVecOperand(2, eltSize, numElts);
  Value *product = satDoubledProduct(a, b, W);
  product = satRShr(product, getElemSplat(numElts, W, eltSize), round,
                    /*isSigned=*/true);
  updateOutputReg(satToWidth(product, eltSize, /*toUnsigned=*/false));
}

// SQRDMLAH, SQRDMLSH (FEAT_RDM): Vd's lanes shifted up by the lane width,
// plus or minus twice the product of Vn and Vm, plus the rounding
// constant; the top half of that, saturated:
//   accum = (Vd << esize) +/- 2 * Vn * Vm + (1 << (esize - 1))
//   Vd = SignedSatQ(accum >> esize, esize)
// all values are signed. scalar forms (v1iN) write one lane; indexed
// forms take Vm's operand from a lane of a 128-bit register
void arm2llvm::lift_sqrdmlah(unsigned opcode) {
  auto &info = getSatInfo(opcode);
  unsigned numElts = info.numElts, eltSize = info.eltSize;
  assert(info.op == SatOp::SQRDMLAH || info.op == SatOp::SQRDMLSH);
  bool subtract = info.op == SatOp::SQRDMLSH;
  // (Vd << esize) and 2 * Vn * Vm each fit in 2 * esize + 1 signed bits,
  // and the rounding constant is small, so 2 * esize + 3 can't wrap
  unsigned W = 2 * eltSize + 3;
  auto wideTy = getVecTy(W, numElts);
  auto acc = readFromVecOperand(1, eltSize, numElts);
  auto a = readFromVecOperand(2, eltSize, numElts);
  auto b = info.indexed ? readSatIndexed(3, eltSize, numElts, getImm(4))
                        : readFromVecOperand(3, eltSize, numElts);
  Value *product = satDoubledProduct(a, b, W);
  Value *accum =
      createRawShl(createSExt(acc, wideTy), getElemSplat(numElts, W, eltSize));
  accum = subtract ? createSub(accum, product) : createAdd(accum, product);
  accum = satRShr(accum, getElemSplat(numElts, W, eltSize), /*round=*/true,
                  /*isSigned=*/true);
  updateOutputReg(satToWidth(accum, eltSize, /*toUnsigned=*/false));
}

// SQDMULL: twice the widening product, saturated.
// SQDMLAL, SQDMLSL: that saturated product added to or subtracted from
// the wide lanes of Vd, saturated again.
// a 64-bit source arrangement (v4i16_v4i32) reads the low halves of the
// sources; a 128-bit one (v8i16_v4i32, the "2" form) the high halves.
// indexed forms take Vm's lane from the last operand
void arm2llvm::lift_sqdmull(unsigned opcode) {
  auto &info = getSatInfo(opcode);
  unsigned numElts = info.numElts, eltSize = info.eltSize;
  bool accumulate, subtract = false;
  switch (info.op) {
  case SatOp::SQDMULL:
    accumulate = false;
    break;
  case SatOp::SQDMLAL:
    accumulate = true;
    break;
  case SatOp::SQDMLSL:
    accumulate = true, subtract = true;
    break;
  default:
    llvm_unreachable("not a saturating doubling multiply long");
  }
  int nIdx = accumulate ? 2 : 1;
  bool isUpper = numElts * eltSize == 128;
  unsigned lanes = isUpper ? numElts / 2 : numElts;
  unsigned W = 2 * eltSize + 2;
  auto wideTy = getVecTy(W, lanes);

  auto a = readFromVecOperand(nIdx, eltSize, numElts, isUpper);
  Value *b;
  if (info.indexed)
    b = readSatIndexed(nIdx + 1, eltSize, lanes, getImm(nIdx + 2));
  else
    b = readFromVecOperand(nIdx + 1, eltSize, numElts, isUpper);
  Value *product = satDoubledProduct(a, b, W);
  Value *res = satToWidth(product, 2 * eltSize, /*toUnsigned=*/false);
  if (accumulate) {
    auto acc = createSExt(readFromVecOperand(1, 2 * eltSize, lanes), wideTy);
    auto p = createSExt(res, wideTy);
    auto sum = subtract ? createSub(acc, p) : createAdd(acc, p);
    res = satToWidth(sum, 2 * eltSize, /*toUnsigned=*/false);
  }
  updateOutputReg(res);
}
