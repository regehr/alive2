define <4 x bfloat> @f(<4 x bfloat> %a) {
  %r = call <4 x bfloat> @llvm.copysign(<4 x bfloat> %a, <4 x bfloat> <bfloat 1.0, bfloat 1.0, bfloat 1.0, bfloat 1.0>)
  ret <4 x bfloat> %r
}
