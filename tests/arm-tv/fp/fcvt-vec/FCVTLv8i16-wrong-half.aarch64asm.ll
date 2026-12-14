; CHECK: 1 incorrect transformations

; llc's fcvtl2 (upper half) replaced by fcvtl (lower half)

define <4 x float> @f(<8 x half> %a) {
  %h = shufflevector <8 x half> %a, <8 x half> poison, <4 x i32> <i32 4, i32 5, i32 6, i32 7>
  %r = fpext <4 x half> %h to <4 x float>
  ret <4 x float> %r
}
