define <4 x bfloat> @f(<4 x float> %x) "target-features"="+zvfbfmin" {
  %r = fptrunc <4 x float> %x to <4 x bfloat>
  ret <4 x bfloat> %r
}
