declare <4 x bfloat> @g(<4 x bfloat>)
define <4 x bfloat> @f(<4 x bfloat> %a) "target-features"="+zvfbfmin" {
  %r = call <4 x bfloat> @g(<4 x bfloat> %a)
  ret <4 x bfloat> %r
}
