define <2 x i64> @f(<2 x i64> %acc, <2 x i32> %a, <4 x i32> %b) {
  %al = shufflevector <2 x i32> %a, <2 x i32> poison, <2 x i32> <i32 0, i32 1>
  %bs = shufflevector <4 x i32> %b, <4 x i32> poison, <2 x i32> <i32 1, i32 1>
  %ae = zext <2 x i32> %al to <2 x i64>
  %be = zext <2 x i32> %bs to <2 x i64>
  %m = mul <2 x i64> %ae, %be
  %r = add <2 x i64> %acc, %m
  ret <2 x i64> %r
}
