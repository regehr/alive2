define <8 x i16> @f(<8 x half> %x, <8 x half> %y) "target-features"="+fullfp16" {
  %r = fcmp olt <8 x half> %x, %y
  %s = sext <8 x i1> %r to <8 x i16>
  ret <8 x i16> %s
}
