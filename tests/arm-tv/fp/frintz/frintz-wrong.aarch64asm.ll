; CHECK: 1 incorrect transformations
;
; trunc lifted from frintn (round to nearest, ties to even) instead of
; frintz (round toward zero).
define float @f(float %x) {
  %r = call float @llvm.trunc.f32(float %x)
  ret float %r
}
