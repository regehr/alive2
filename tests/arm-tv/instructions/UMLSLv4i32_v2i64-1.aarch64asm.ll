; umlsl2 subtracts the widened product from the accumulator, of the upper halves of the sources
define <2 x i64> @f(<2 x i64> %acc, <4 x i32> %a, <4 x i32> %b) {
  %ah = shufflevector <4 x i32> %a, <4 x i32> poison, <2 x i32> <i32 2, i32 3>
  %bh = shufflevector <4 x i32> %b, <4 x i32> poison, <2 x i32> <i32 2, i32 3>
  %x = zext <2 x i32> %ah to <2 x i64>
  %y = zext <2 x i32> %bh to <2 x i64>
  %m = mul <2 x i64> %x, %y
  %r = sub <2 x i64> %acc, %m
  ret <2 x i64> %r
}
