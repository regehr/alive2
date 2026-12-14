; saddlp adds adjacent pairs of elements, widened
define <1 x i64> @f(<2 x i32> %a) {
  %x = sext <2 x i32> %a to <2 x i64>
  %e = shufflevector <2 x i64> %x, <2 x i64> poison, <1 x i32> <i32 0>
  %o = shufflevector <2 x i64> %x, <2 x i64> poison, <1 x i32> <i32 1>
  %s = add <1 x i64> %e, %o
  %r = add <1 x i64> %s, zeroinitializer
  ret <1 x i64> %r
}
