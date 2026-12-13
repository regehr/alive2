; fmadd s0, s0, s2, s1 computes s0 * s2 + s1 with a single rounding; s2
; is a constant to keep the solver fast
define float @f(float %a, float %b) {
  %r = call float @llvm.fma.f32(float %a, float 3.0, float %b)
  ret float %r
}
