define <4 x half> @f(<4 x half> %a, <4 x half> %b) "target-features"="+zvfh" {
  %r = fdiv <4 x half> %a, %b
  ret <4 x half> %r
}
