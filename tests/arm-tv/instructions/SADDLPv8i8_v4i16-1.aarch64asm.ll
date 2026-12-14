; saddlp adds adjacent pairs of elements, widened
define <4 x i16> @f(<8 x i8> %a) {
  %x = sext <8 x i8> %a to <8 x i16>
  %e = shufflevector <8 x i16> %x, <8 x i16> poison, <4 x i32> <i32 0, i32 2, i32 4, i32 6>
  %o = shufflevector <8 x i16> %x, <8 x i16> poison, <4 x i32> <i32 1, i32 3, i32 5, i32 7>
  %s = add <4 x i16> %e, %o
  %r = add <4 x i16> %s, zeroinitializer
  ret <4 x i16> %r
}
