; GlobalISel turns "x < 0.0 ? 0.0 : x" into fmax (fmaxm.s on RV64). For
; x = -0.0 the compare is false, so the source returns -0.0, but the target
; returns +0.0. No NaN is involved: nofpclass(nan) rules them out.
;
; CombinerHelper::matchFPSelectToMinMax skips its check for zeros when it picks
; G_FMAXIMUM or G_FMINIMUM, on the grounds that those order -0.0 below +0.0. But
; the fcmp treats the two zeros as equal, so the select can return the other one.
;
; reproduce with
;   build/backend-tv -mtriple=aarch64-unknown-linux-gnu --global-isel <this file>
;   build/backend-tv -mtriple=riscv64-unknown-linux-gnu -mattr=+rva23u64 \
;     --global-isel <this file>
; which both report "Value mismatch". Without --global-isel, both verify.
;
; found in InstCombine/fptrunc.ll, fptrunc_max

define float @f(float nofpclass(nan) %x) {
  %c = fcmp olt float %x, 0.0
  %r = select i1 %c, float 0.0, float %x
  ret float %r
}
