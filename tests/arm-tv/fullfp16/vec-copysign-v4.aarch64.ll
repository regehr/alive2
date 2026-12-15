define <4 x half> @f(<4 x half> %x, <4 x half> %y) "target-features"="+fullfp16" {
  %r = call <4 x half> @llvm.copysign.v4f16(<4 x half> %x, <4 x half> %y)
  ret <4 x half> %r
}
