define <8 x half> @f(<8 x half> %a, half %b) {
  %r = insertelement <8 x half> %a, half %b, i32 2
  ret <8 x half> %r
}
