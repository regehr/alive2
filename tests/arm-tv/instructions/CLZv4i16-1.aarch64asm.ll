; clz of zero is the element width
define <4 x i16> @f(<4 x i16> %a) {
  %r = call <4 x i16> @llvm.ctlz.v4i16(<4 x i16> %a, i1 false)
  ret <4 x i16> %r
}
