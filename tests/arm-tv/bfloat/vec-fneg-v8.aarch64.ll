define <8 x bfloat> @f(<8 x bfloat> %a) {
  %r = fneg <8 x bfloat> %a
  ret <8 x bfloat> %r
}
