; smax(undef, x) is at least x, but the target can return less than x.
; GlobalISel's expansion compares and selects the undef operand without
; freezing it, so the compare and the select can see different values.
; riscv64 verifies.
;
; reproduce with
;   build/backend-tv -mtriple=aarch64-unknown-linux-gnu --global-isel <this file>
; which reports "Value mismatch". Without --global-isel, it verifies.
;
; found in InstSimplify/maxmin_intrinsics.ll, smax_undef

define i81 @f(i81 %x) {
  %r = call i81 @llvm.smax.i81(i81 undef, i81 %x)
  ret i81 %r
}
