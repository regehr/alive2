; uabal adds the widened absolute difference to the accumulator
define <2 x i64> @f(<2 x i64> %acc, <2 x i32> %a, <2 x i32> %b) {
  %x = zext <2 x i32> %a to <2 x i64>
  %y = zext <2 x i32> %b to <2 x i64>
  %d = sub <2 x i64> %x, %y
  %m = call <2 x i64> @llvm.abs.v2i64(<2 x i64> %d, i1 false)
  %r = add <2 x i64> %acc, %m
  ret <2 x i64> %r
}
