define <8 x float> @f(<8 x bfloat> %x) "target-features"="+zvfbfmin" {
  %r = fpext <8 x bfloat> %x to <8 x float>
  ret <8 x float> %r
}
