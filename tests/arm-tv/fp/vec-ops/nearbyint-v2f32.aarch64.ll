define <2 x float> @f(<2 x float> %x) {
  %r = call <2 x float> @llvm.nearbyint.v2f32(<2 x float> %x)
  ret <2 x float> %r
}
