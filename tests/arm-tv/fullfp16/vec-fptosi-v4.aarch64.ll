define <4 x i16> @f(<4 x half> %x) "target-features"="+fullfp16" {
  %r = fptosi <4 x half> %x to <4 x i16>
  ret <4 x i16> %r
}
