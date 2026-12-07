define <2 x float> @f(<2 x float> %0, <2 x float> %1) {
  %3 = call <2 x float> @llvm.maximum.v2f32(<2 x float> %0, <2 x float> %1)
  ret <2 x float> %3
}
