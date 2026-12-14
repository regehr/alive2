; elementwise umax
define <4 x i16> @f(<4 x i16> %a, <4 x i16> %b) {
  %r = call <4 x i16> @llvm.umax.v4i16(<4 x i16> %a, <4 x i16> %b)
  ret <4 x i16> %r
}
