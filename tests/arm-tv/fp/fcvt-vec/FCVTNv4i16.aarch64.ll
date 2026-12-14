define <4 x half> @f(<4 x float> %a) {
  %r = fptrunc <4 x float> %a to <4 x half>
  ret <4 x half> %r
}
