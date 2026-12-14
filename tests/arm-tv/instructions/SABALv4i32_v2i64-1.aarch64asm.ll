; sabal2 adds the widened absolute difference to the accumulator, of the upper halves of the sources
define <2 x i64> @f(<2 x i64> %acc, <4 x i32> %a, <4 x i32> %b) {
  %ah = shufflevector <4 x i32> %a, <4 x i32> poison, <2 x i32> <i32 2, i32 3>
  %bh = shufflevector <4 x i32> %b, <4 x i32> poison, <2 x i32> <i32 2, i32 3>
  %x = sext <2 x i32> %ah to <2 x i64>
  %y = sext <2 x i32> %bh to <2 x i64>
  %d = sub <2 x i64> %x, %y
  %m = call <2 x i64> @llvm.abs.v2i64(<2 x i64> %d, i1 false)
  %r = add <2 x i64> %acc, %m
  ret <2 x i64> %r
}
