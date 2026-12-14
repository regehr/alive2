define <4 x float> @f(<4 x bfloat> %a) {
  %r = fpext <4 x bfloat> %a to <4 x float>
  ret <4 x float> %r
}
