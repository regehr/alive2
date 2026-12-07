define <4 x float> @f(<4 x float> %0, <4 x float> %1) {
  %3 = call <4 x float> @llvm.minimumnum.v4f32(<4 x float> %0, <4 x float> %1)
  ret <4 x float> %3
}
