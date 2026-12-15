define <4 x half> @f(<4 x half> %a) "target-features"="+zvfh" {
  %r = fneg <4 x half> %a
  ret <4 x half> %r
}
