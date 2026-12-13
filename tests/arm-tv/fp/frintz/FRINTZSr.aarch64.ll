define float @f(float %x) {
  %r = call float @llvm.trunc.f32(float %x)
  ret float %r
}
