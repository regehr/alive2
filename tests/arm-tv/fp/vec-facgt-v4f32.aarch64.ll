define <4 x i32> @f(<4 x float> %x, <4 x float> %y) {
  %a = call <4 x float> @llvm.fabs.v4f32(<4 x float> %x)
  %b = call <4 x float> @llvm.fabs.v4f32(<4 x float> %y)
  %c = fcmp ogt <4 x float> %a, %b
  %r = sext <4 x i1> %c to <4 x i32>
  ret <4 x i32> %r
}
