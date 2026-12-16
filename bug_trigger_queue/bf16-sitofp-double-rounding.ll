; sitofp i32 -> bfloat is double-rounded on RISC-V without Zfbfmin
;
; llc -mtriple=riscv64 -mattr=+rva23u64 emits
;
;   fcvt.s.w  fa0, a0        # i32 -> f32, rounds
;   call      __truncsfbf2   # f32 -> bf16, rounds again
;
; For %a = 0x3fdfffe0 (1071644640) the correctly rounded bfloat is 0x4e7f
; (1069547520): the two neighbors are 1069547520 and 1073741824, with
; midpoint 1071644672, and %a is 32 below the midpoint. fcvt.s.w rounds %a
; up to 1071644672 (0x4e7f8000), exactly the midpoint, and __truncsfbf2
; then rounds the tie to even, giving 0x4e80 (1073741824).
;
; reproduce with
;   build/backend-tv -mtriple=riscv64-unknown-linux-gnu -mattr=+rva23u64 \
;     bf16-sitofp-double-rounding.ll
; which reports "Value mismatch" with %a = #x3fdfffe0
;
; uitofp i32 and sitofp/uitofp i64 -> bfloat go wrong the same way
; (backend-tv finds %a = 0x88800003 for uitofp i32, and
; %a = 0x0000808000000048 for sitofp i64). i16 is fine: every i16 is exact
; in f32.
;
; With +zfbfmin, llc converts through f64 and rounds to odd before
; fcvt.bf16.s, and AArch64 uses fcvtxn (round to odd), so both are correct.
; Plain x86_64 emits cvtsi2ss and then rounds to nearest even, which has the
; same double rounding, so the bug is probably in generic lowering rather
; than in the RISC-V backend.
;
; found by the logs-rv64 run: CodeGen/RISCV/bfloat-convert.ll fcvt_bf16_w and
; fcvt_bf16_wu, and CodeGen/RISCV/xandesbfhcvt-d.ll

define bfloat @f(i32 %a) {
  %r = sitofp i32 %a to bfloat
  ret bfloat %r
}
