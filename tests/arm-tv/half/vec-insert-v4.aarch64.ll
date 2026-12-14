define <4 x half> @f(<4 x half> %a, half %b) {
  %r = insertelement <4 x half> %a, half %b, i32 2
  ret <4 x half> %r
}
