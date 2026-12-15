define <4 x half> @f(<4 x i16> %x) "target-features"="+fullfp16" {
  %r = uitofp <4 x i16> %x to <4 x half>
  ret <4 x half> %r
}
