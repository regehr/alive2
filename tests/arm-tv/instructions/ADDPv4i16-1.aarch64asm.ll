define <4 x i16> @f(<4 x i16> %a, <4 x i16> %b) {
  %e = shufflevector <4 x i16> %a, <4 x i16> %b, <4 x i32> <i32 0, i32 2, i32 4, i32 6>
  %o = shufflevector <4 x i16> %a, <4 x i16> %b, <4 x i32> <i32 1, i32 3, i32 5, i32 7>
  %r = add <4 x i16> %e, %o
  ret <4 x i16> %r
}
