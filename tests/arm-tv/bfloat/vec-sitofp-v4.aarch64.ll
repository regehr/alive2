define <4 x bfloat> @f(<4 x i16> %a) {
  %r = sitofp <4 x i16> %a to <4 x bfloat>
  ret <4 x bfloat> %r
}
