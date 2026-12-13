define <4 x i16> @f(<4 x i16> %a, <4 x i16> %b) {
  %r = shufflevector <4 x i16> %a, <4 x i16> %b, <4 x i32> <i32 0, i32 4, i32 1, i32 5>
  ret <4 x i16> %r
}
