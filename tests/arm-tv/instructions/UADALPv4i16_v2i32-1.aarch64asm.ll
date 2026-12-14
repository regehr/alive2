; uadalp adds adjacent pairs of elements, widened, to the accumulator
define <2 x i32> @f(<2 x i32> %acc, <4 x i16> %a) {
  %x = zext <4 x i16> %a to <4 x i32>
  %e = shufflevector <4 x i32> %x, <4 x i32> poison, <2 x i32> <i32 0, i32 2>
  %o = shufflevector <4 x i32> %x, <4 x i32> poison, <2 x i32> <i32 1, i32 3>
  %s = add <2 x i32> %e, %o
  %r = add <2 x i32> %s, %acc
  ret <2 x i32> %r
}
