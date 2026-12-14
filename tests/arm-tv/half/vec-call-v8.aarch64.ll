declare <8 x half> @g(<8 x half>)
define <8 x half> @f(<8 x half> %a) {
  %r = call <8 x half> @g(<8 x half> %a)
  ret <8 x half> %r
}
