; smull2 by element multiplies the upper half of the first source by one
; element of the second, widening; the element is the constant -3 to keep
; the solver fast
define <4 x i32> @f(<8 x i16> %a) {
  %h = shufflevector <8 x i16> %a, <8 x i16> poison, <4 x i32> <i32 4, i32 5, i32 6, i32 7>
  %x = sext <4 x i16> %h to <4 x i32>
  %r = mul <4 x i32> %x, splat (i32 -3)
  ret <4 x i32> %r
}
