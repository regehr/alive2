; uadalp adds adjacent pairs of elements, widened, to the accumulator
define <1 x i64> @f(<1 x i64> %acc, <2 x i32> %a) {
  %x = zext <2 x i32> %a to <2 x i64>
  %e = shufflevector <2 x i64> %x, <2 x i64> poison, <1 x i32> <i32 0>
  %o = shufflevector <2 x i64> %x, <2 x i64> poison, <1 x i32> <i32 1>
  %s = add <1 x i64> %e, %o
  %r = add <1 x i64> %s, %acc
  ret <1 x i64> %r
}
