; fnmadd computes -(n*m) - a with a single rounding. m is a constant
; to keep the solver fast
define float @f(float %n, float %unused, float %a) {
  %nn = fneg float %n
  %na = fneg float %a
  %r = call float @llvm.fma.f32(float %nn, float 3.0, float %na)
  ret float %r
}
