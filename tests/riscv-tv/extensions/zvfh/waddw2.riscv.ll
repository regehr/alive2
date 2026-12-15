define <2 x float> @f(<2 x float> %x, <2 x half> %b) "target-features"="+zvfh" {
  %y = fpext <2 x half> %b to <2 x float>
  %r = fadd <2 x float> %x, %y
  ret <2 x float> %r
}
