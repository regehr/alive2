; CHECK: 1 incorrect transformations

; llc's fcvtn2 replaced by fcvtn, which writes the low half and zeroes the
; high half instead of keeping the low half

define <8 x half> @f(<4 x half> %lo, <4 x float> %a) {
  %t = fptrunc <4 x float> %a to <4 x half>
  %r = shufflevector <4 x half> %lo, <4 x half> %t, <8 x i32> <i32 0, i32 1, i32 2, i32 3, i32 4, i32 5, i32 6, i32 7>
  ret <8 x half> %r
}
