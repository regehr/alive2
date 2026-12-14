define <4 x bfloat> @f(<4 x bfloat> %a) {
  %r = call <4 x bfloat> @llvm.fabs(<4 x bfloat> %a)
  ret <4 x bfloat> %r
}
