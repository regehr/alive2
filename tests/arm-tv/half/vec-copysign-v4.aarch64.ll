define <4 x half> @f(<4 x half> %a) {
  %r = call <4 x half> @llvm.copysign(<4 x half> %a, <4 x half> <half 1.0, half 1.0, half 1.0, half 1.0>)
  ret <4 x half> %r
}
