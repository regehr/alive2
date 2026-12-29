; usub.sat(undef, a) is at most 255 - a, but the target can return more, e.g.
; 254 for a = 2. GlobalISel's expansion uses the undef operand in both the
; compare and the subtraction without freezing it, so they can see different
; values. aarch64 verifies.
;
; reproduce with
;   build/backend-tv -mtriple=riscv64-unknown-linux-gnu -mattr=+rva23u64 \
;     --global-isel <this file>
; which reports "Value mismatch". Without --global-isel, it verifies.
;
; found in InstSimplify/saturating-add-sub.ll, usub_scalar_undef_commute

define i8 @f(i8 %a) {
  %r = call i8 @llvm.usub.sat.i8(i8 undef, i8 %a)
  ret i8 %r
}
