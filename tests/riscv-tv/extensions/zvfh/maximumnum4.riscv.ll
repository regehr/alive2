define <4 x half> @f(<4 x half> %a, <4 x half> %b) "target-features"="+zvfh" {
  %r = call <4 x half> @llvm.maximumnum.v4f16(<4 x half> %a, <4 x half> %b)
  ret <4 x half> %r
}
