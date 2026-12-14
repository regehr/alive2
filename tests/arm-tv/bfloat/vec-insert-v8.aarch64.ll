define <8 x bfloat> @f(<8 x bfloat> %a, bfloat %b) {
  %r = insertelement <8 x bfloat> %a, bfloat %b, i32 2
  ret <8 x bfloat> %r
}
