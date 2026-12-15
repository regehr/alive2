define <8 x half> @f(<8 x half> %x) "target-features"="+fullfp16" {
  %r = fneg <8 x half> %x
  ret <8 x half> %r
}
