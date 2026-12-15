define <4 x float> @f(<4 x half> %a) "target-features"="+zvfh" {
  %r = fpext <4 x half> %a to <4 x float>
  ret <4 x float> %r
}
