define <32 x bfloat> @f(<32 x bfloat> %a, <32 x bfloat> %b) "target-features"="+zvfbfmin" {
  ret <32 x bfloat> %b
}
