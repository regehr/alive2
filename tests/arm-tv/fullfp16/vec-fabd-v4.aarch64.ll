define <4 x half> @f(<4 x half> %x, <4 x half> %y) "target-features"="+fullfp16" {
  %a = fsub <4 x half> %x, %y
  %r = call <4 x half> @llvm.fabs.v4f16(<4 x half> %a)
  ret <4 x half> %r
}
