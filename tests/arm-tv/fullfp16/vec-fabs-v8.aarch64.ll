define <8 x half> @f(<8 x half> %x) "target-features"="+fullfp16" {
  %r = call <8 x half> @llvm.fabs.v8f16(<8 x half> %x)
  ret <8 x half> %r
}
