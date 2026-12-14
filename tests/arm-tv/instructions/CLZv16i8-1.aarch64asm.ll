; clz of zero is the element width
define <16 x i8> @f(<16 x i8> %a) {
  %r = call <16 x i8> @llvm.ctlz.v16i8(<16 x i8> %a, i1 false)
  ret <16 x i8> %r
}
