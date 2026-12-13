define <4 x i16> @f(<4 x i16> %a) {
  %r = call <4 x i16> @llvm.abs.v4i16(<4 x i16> %a, i1 false)
  ret <4 x i16> %r
}
