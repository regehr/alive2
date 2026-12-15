define <4 x half> @f(<4 x half> %x) "target-features"="+fullfp16" {
  %r = fneg <4 x half> %x
  ret <4 x half> %r
}
