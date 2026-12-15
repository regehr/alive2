define <2 x i16> @f(<2 x half> %a) "target-features"="+zvfh" {
  %r = fptoui <2 x half> %a to <2 x i16>
  ret <2 x i16> %r
}
