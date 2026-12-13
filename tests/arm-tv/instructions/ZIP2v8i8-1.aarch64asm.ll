define <8 x i8> @f(<8 x i8> %a, <8 x i8> %b) {
  %r = shufflevector <8 x i8> %a, <8 x i8> %b, <8 x i32> <i32 4, i32 12, i32 5, i32 13, i32 6, i32 14, i32 7, i32 15>
  ret <8 x i8> %r
}
