define <4 x half> @f(<4 x half> %a, half %s) "target-features"="+zvfh" {
  %r = insertelement <4 x half> %a, half %s, i64 0
  ret <4 x half> %r
}
