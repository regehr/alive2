define <2 x float> @f(<2 x float> %x, <2 x float> %y) {
  %r = fsub <2 x float> %x, %y
  ret <2 x float> %r
}
