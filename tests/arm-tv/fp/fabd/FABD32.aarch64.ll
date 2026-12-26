define float @f(float %a, float %b) {
  %d = fsub float %a, %b
  %r = call float @llvm.fabs.f32(float %d)
  ret float %r
}
