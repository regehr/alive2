; uzp2 takes the odd-numbered elements of the concatenation of the sources
define <8 x i8> @f(<8 x i8> %a, <8 x i8> %b) {
  %r = shufflevector <8 x i8> %a, <8 x i8> %b, <8 x i32> <i32 1, i32 3, i32 5, i32 7, i32 9, i32 11, i32 13, i32 15>
  ret <8 x i8> %r
}
