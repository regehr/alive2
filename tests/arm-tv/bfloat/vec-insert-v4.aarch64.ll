define <4 x bfloat> @f(<4 x bfloat> %a, bfloat %b) {
  %r = insertelement <4 x bfloat> %a, bfloat %b, i32 2
  ret <4 x bfloat> %r
}
