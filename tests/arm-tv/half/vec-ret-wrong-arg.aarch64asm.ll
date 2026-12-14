; CHECK: 1 incorrect transformations

; returns the first vector argument (v0) instead of the second (v1)

define <4 x half> @f(<4 x half> %a, <4 x half> %b) {
  ret <4 x half> %b
}
