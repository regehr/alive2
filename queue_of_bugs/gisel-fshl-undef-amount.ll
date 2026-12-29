; GlobalISel's expansion of a funnel shift uses the amount more than once,
; without freezing it, so the uses of undef can see different values. For
; x = y = 0 the source returns 0 for any amount, but the AArch64 target
; returns -1.
;
; This is the scalar GlobalISel version of
; funnel-shift-undef-vector-amount.ll, which is about SelectionDAG.
;
; reproduce with
;   build/backend-tv -mtriple=aarch64-unknown-linux-gnu --global-isel <this file>
;   build/backend-tv -mtriple=riscv64-unknown-linux-gnu -mattr=+rva23u64 \
;     --global-isel <this file>
; which both report "Value mismatch". Without --global-isel, both verify.
;
; found in InstCombine/fsh.ll, fshl_undef_shift_amount

define i32 @f(i32 %x, i32 %y) {
  %r = call i32 @llvm.fshl.i32(i32 %x, i32 %y, i32 undef)
  ret i32 %r
}
