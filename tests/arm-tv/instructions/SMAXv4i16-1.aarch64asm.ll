; elementwise smax
define <4 x i16> @f(<4 x i16> %a, <4 x i16> %b) {
  %r = call <4 x i16> @llvm.smax.v4i16(<4 x i16> %a, <4 x i16> %b)
  ret <4 x i16> %r
}
