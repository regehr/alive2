define <4 x bfloat> @f(<4 x float> %a) {
  %r = fptrunc <4 x float> %a to <4 x bfloat>
  ret <4 x bfloat> %r
}
