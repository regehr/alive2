define <8 x half> @f(<8 x half> %x, <8 x half> %y, <8 x half> %a, <8 x half> %b) "target-features"="+fullfp16" {
  %c = fcmp olt <8 x half> %x, %y
  %r = select <8 x i1> %c, <8 x half> %a, <8 x half> %b
  ret <8 x half> %r
}
