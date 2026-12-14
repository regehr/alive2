define <8 x half> @f(<8 x half> %a) {
  %r = fneg <8 x half> %a
  ret <8 x half> %r
}
