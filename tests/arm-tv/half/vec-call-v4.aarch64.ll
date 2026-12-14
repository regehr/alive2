declare <4 x half> @g(<4 x half>)
define <4 x half> @f(<4 x half> %a) {
  %r = call <4 x half> @g(<4 x half> %a)
  ret <4 x half> %r
}
