define <4 x i8> @f(<4 x half> %a) "target-features"="+zvfh" {
  %r = fptoui <4 x half> %a to <4 x i8>
  ret <4 x i8> %r
}
