; fnmsub computes n*m - a with a single rounding. m is a constant to
; keep the solver fast
define float @f(float %n, float %unused, float %a) {
  %na = fneg float %a
  %r = call float @llvm.fma.f32(float %n, float 3.0, float %na)
  ret float %r
}
