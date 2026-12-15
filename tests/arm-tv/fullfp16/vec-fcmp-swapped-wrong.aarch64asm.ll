; CHECK: 1 incorrect transformations
define <4 x i16> @f(<4 x half> %x, <4 x half> %y) "target-features"="+fullfp16" {
  %c = fcmp olt <4 x half> %x, %y
  %r = sext <4 x i1> %c to <4 x i16>
  ret <4 x i16> %r
}
