; BFCVTN writes the low half of Vd (and zeroes the rest), BFCVTN2 the high
; half, keeping the low one
define <8 x bfloat> @f(<4 x float> %a, <4 x float> %b) "target-features"="+bf16" {
  %x = fptrunc <4 x float> %a to <4 x bfloat>
  %y = fptrunc <4 x float> %b to <4 x bfloat>
  %r = shufflevector <4 x bfloat> %x, <4 x bfloat> %y, <8 x i32> <i32 0, i32 1, i32 2, i32 3, i32 4, i32 5, i32 6, i32 7>
  ret <8 x bfloat> %r
}
