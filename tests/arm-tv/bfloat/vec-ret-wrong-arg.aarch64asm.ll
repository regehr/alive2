; CHECK: 1 incorrect transformations

; returns the first vector argument (v0) instead of the second (v1)

define <4 x bfloat> @f(<4 x bfloat> %a, <4 x bfloat> %b) {
  ret <4 x bfloat> %b
}
