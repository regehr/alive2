; GlobalISel turns "x < 1.0 ? x : 1.0" into fminnm. For an SNaN x the compare is
; false, so the source returns 1.0, but fminnm returns a NaN.
;
; CombinerHelper::matchFPSelectToMinMax picks G_FMINNUM when the select returns
; the non-NaN operand, which is wrong if x can be an SNaN. riscv64 verifies.
;
; reproduce with
;   build/backend-tv -mtriple=aarch64-unknown-linux-gnu --global-isel <this file>
; which reports "Value mismatch". Without --global-isel, it verifies.
;
; found in CodeGen/AArch64/fmaximumnum-fminimumnum-select.ll, min_arg

define float @f(float %x) {
  %c = fcmp olt float %x, 1.0
  %r = select i1 %c, float %x, float 1.0
  ret float %r
}
