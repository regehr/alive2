; orr with a shifted 8-bit immediate
define <4 x i16> @f(<4 x i16> %a) {
  %r = or <4 x i16> %a, splat (i16 13312)
  ret <4 x i16> %r
}
