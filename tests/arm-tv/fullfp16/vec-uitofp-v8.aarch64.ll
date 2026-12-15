define <8 x half> @f(<8 x i16> %x) "target-features"="+fullfp16" {
  %r = uitofp <8 x i16> %x to <8 x half>
  ret <8 x half> %r
}
