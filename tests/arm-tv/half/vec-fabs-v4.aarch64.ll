define <4 x half> @f(<4 x half> %a) {
  %r = call <4 x half> @llvm.fabs(<4 x half> %a)
  ret <4 x half> %r
}
