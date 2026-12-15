define <8 x half> @f(<8 x half> %x, <8 x half> %y) "target-features"="+fullfp16" {
  %r = call <8 x half> @llvm.copysign.v8f16(<8 x half> %x, <8 x half> %y)
  ret <8 x half> %r
}
