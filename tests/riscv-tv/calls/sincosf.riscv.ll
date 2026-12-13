; llc merges these into one call: sincosf(x, &s, &c)

define float @f(float %x) {
  %s = call float @llvm.sin.f32(float %x)
  %c = call float @llvm.cos.f32(float %x)
  %r = fsub float %s, %c
  ret float %r
}
