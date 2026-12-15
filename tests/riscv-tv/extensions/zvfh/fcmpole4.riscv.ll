define <4 x i16> @f(<4 x half> %a, <4 x half> %b) "target-features"="+zvfh" {
  %c = fcmp ole <4 x half> %a, %b
  %r = sext <4 x i1> %c to <4 x i16>
  ret <4 x i16> %r
}
