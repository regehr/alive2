; smlsl2 subtracts the widened product of the upper halves from the
; accumulator; one operand is the constant -3 to keep the solver fast
define <8 x i16> @f(<8 x i16> %acc, <16 x i8> %a) {
  %ah = shufflevector <16 x i8> %a, <16 x i8> poison, <8 x i32> <i32 8, i32 9, i32 10, i32 11, i32 12, i32 13, i32 14, i32 15>
  %x = sext <8 x i8> %ah to <8 x i16>
  %m = mul <8 x i16> %x, splat (i16 -3)
  %r = sub <8 x i16> %acc, %m
  ret <8 x i16> %r
}
