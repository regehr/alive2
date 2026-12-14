; smlsl2 subtracts the widened product of the upper halves from the
; accumulator; one operand is the constant -3 to keep the solver fast
define <2 x i64> @f(<2 x i64> %acc, <4 x i32> %a) {
  %ah = shufflevector <4 x i32> %a, <4 x i32> poison, <2 x i32> <i32 2, i32 3>
  %x = sext <2 x i32> %ah to <2 x i64>
  %m = mul <2 x i64> %x, splat (i64 -3)
  %r = sub <2 x i64> %acc, %m
  ret <2 x i64> %r
}
