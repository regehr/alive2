define <4 x i16> @f(<4 x i16> %a, <4 x i16> %b) {
  %r = shufflevector <4 x i16> %a, <4 x i16> %b, <4 x i32> <i32 2, i32 6, i32 3, i32 7>
  ret <4 x i16> %r
}
