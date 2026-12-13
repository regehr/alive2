define float @f(float %x) {
  %r = call float @llvm.roundeven.f32(float %x)
  ret float %r
}
