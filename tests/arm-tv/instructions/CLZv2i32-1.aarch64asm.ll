; clz of zero is the element width
define <2 x i32> @f(<2 x i32> %a) {
  %r = call <2 x i32> @llvm.ctlz.v2i32(<2 x i32> %a, i1 false)
  ret <2 x i32> %r
}
