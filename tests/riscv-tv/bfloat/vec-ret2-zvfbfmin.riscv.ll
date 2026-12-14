define <4 x bfloat> @f(<4 x bfloat> %a, <4 x bfloat> %b) "target-features"="+zvfbfmin" {
  ret <4 x bfloat> %b
}
