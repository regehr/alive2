; A vector funnel shift by undef becomes (x << 1) | y, which isn't the result
; for any shift amount. For x = 8, y = 1 it gives 17.
;
; TargetLowering::expandFunnelShift uses the amount twice, without freezing
; it, so the two uses of undef are folded inconsistently. fshl fails too. The
; scalar version, and a frozen amount, verify.
;
; reproduce with
;   build/backend-tv -mtriple=aarch64-unknown-linux-gnu <this file>
;   build/backend-tv -mtriple=riscv64-unknown-linux-gnu -mattr=+rva23u64 \
;     <this file>
; which both report "Value mismatch"
;
; found in InstCombine/fsh.ll, fshr_undef_shift_amount_vec

define <2 x i32> @f(<2 x i32> %x, <2 x i32> %y) {
  %r = call <2 x i32> @llvm.fshr.v2i32(<2 x i32> %x, <2 x i32> %y, <2 x i32> undef)
  ret <2 x i32> %r
}
