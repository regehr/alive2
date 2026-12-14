; CHECK: 1 incorrect transformations

; returns the first vector argument (v8) instead of the second (v9)

define <4 x bfloat> @f(<4 x bfloat> %a, <4 x bfloat> %b) "target-features"="+zvfbfmin" {
  ret <4 x bfloat> %b
}
