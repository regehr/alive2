define <4 x half> @f(<4 x half> %x) "target-features"="+fullfp16" {
  %r = call <4 x half> @llvm.nearbyint.v4f16(<4 x half> %x)
  ret <4 x half> %r
}
