; smull2 by element multiplies the upper half of the first source by one
; element of the second, widening; the element is the constant -3 to keep
; the solver fast
define <2 x i64> @f(<4 x i32> %a) {
  %h = shufflevector <4 x i32> %a, <4 x i32> poison, <2 x i32> <i32 2, i32 3>
  %x = sext <2 x i32> %h to <2 x i64>
  %r = mul <2 x i64> %x, splat (i64 -3)
  ret <2 x i64> %r
}
