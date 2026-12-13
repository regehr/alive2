; fmla by element computes a + b * v2[0] with a single rounding; the
; element is a constant to keep the solver fast
define float @f(float %a, float %b) {
  %r = call float @llvm.fma.f32(float %b, float 3.0, float %a)
  ret float %r
}
