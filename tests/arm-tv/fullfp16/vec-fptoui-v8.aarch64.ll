define <8 x i16> @f(<8 x half> %x) "target-features"="+fullfp16" {
  %r = fptoui <8 x half> %x to <8 x i16>
  ret <8 x i16> %r
}
