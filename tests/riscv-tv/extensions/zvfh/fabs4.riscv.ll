define <4 x half> @f(<4 x half> %a) "target-features"="+zvfh" {
  %r = call <4 x half> @llvm.fabs.v4f16(<4 x half> %a)
  ret <4 x half> %r
}
