define <4 x half> @f(<4 x i8> %a) "target-features"="+zvfh" {
  %r = uitofp <4 x i8> %a to <4 x half>
  ret <4 x half> %r
}
