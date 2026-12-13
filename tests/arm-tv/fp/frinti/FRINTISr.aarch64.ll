define float @f(float %x) {
  %r = call float @llvm.nearbyint.f32(float %x)
  ret float %r
}
