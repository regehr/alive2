define <4 x i32> @f(<4 x i32> %acc, <4 x i16> %a, <8 x i16> %b) {
  %al = shufflevector <4 x i16> %a, <4 x i16> poison, <4 x i32> <i32 0, i32 1, i32 2, i32 3>
  %bs = shufflevector <8 x i16> %b, <8 x i16> poison, <4 x i32> <i32 1, i32 1, i32 1, i32 1>
  %ae = zext <4 x i16> %al to <4 x i32>
  %be = zext <4 x i16> %bs to <4 x i32>
  %m = mul <4 x i32> %ae, %be
  %r = add <4 x i32> %acc, %m
  ret <4 x i32> %r
}
