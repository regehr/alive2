define <4 x i32> @f(<4 x i16> %a, <8 x i16> %b) {
  %bs = shufflevector <8 x i16> %b, <8 x i16> poison, <4 x i32> <i32 1, i32 1, i32 1, i32 1>
  %ae = zext <4 x i16> %a to <4 x i32>
  %be = zext <4 x i16> %bs to <4 x i32>
  %r = mul <4 x i32> %ae, %be
  ret <4 x i32> %r
}
