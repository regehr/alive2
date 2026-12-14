declare <8 x bfloat> @g(<8 x bfloat>)
define <8 x bfloat> @f(<8 x bfloat> %a) {
  %r = call <8 x bfloat> @g(<8 x bfloat> %a)
  ret <8 x bfloat> %r
}
