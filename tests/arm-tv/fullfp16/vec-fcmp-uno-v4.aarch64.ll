define <4 x i16> @f(<4 x half> %x, <4 x half> %y) "target-features"="+fullfp16" {
  %r = fcmp uno <4 x half> %x, %y
  %s = sext <4 x i1> %r to <4 x i16>
  ret <4 x i16> %s
}
