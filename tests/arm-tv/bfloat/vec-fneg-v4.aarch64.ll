define <4 x bfloat> @f(<4 x bfloat> %a) {
  %r = fneg <4 x bfloat> %a
  ret <4 x bfloat> %r
}
