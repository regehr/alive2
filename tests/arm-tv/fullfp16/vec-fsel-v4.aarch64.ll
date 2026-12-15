define <4 x half> @f(<4 x half> %x, <4 x half> %y, <4 x half> %a, <4 x half> %b) "target-features"="+fullfp16" {
  %c = fcmp olt <4 x half> %x, %y
  %r = select <4 x i1> %c, <4 x half> %a, <4 x half> %b
  ret <4 x half> %r
}
