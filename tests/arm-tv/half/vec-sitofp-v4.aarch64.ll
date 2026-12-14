define <4 x half> @f(<4 x i16> %a) {
  %r = sitofp <4 x i16> %a to <4 x half>
  ret <4 x half> %r
}
