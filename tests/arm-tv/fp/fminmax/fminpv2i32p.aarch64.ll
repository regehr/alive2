define float @f(<2 x float> %v) {
  %r = call float @llvm.vector.reduce.fminimum.v2f32(<2 x float> %v)
  ret float %r
}
