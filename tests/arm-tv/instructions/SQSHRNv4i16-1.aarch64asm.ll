define <4 x i16> @f(<4 x i32> %a) {
  %s = ashr <4 x i32> %a, splat (i32 5)
  %c = call <4 x i32> @llvm.smax.v4i32(<4 x i32> %s, <4 x i32> splat (i32 -32768))
  %d = call <4 x i32> @llvm.smin.v4i32(<4 x i32> %c, <4 x i32> splat (i32 32767))
  %r = trunc <4 x i32> %d to <4 x i16>
  ret <4 x i16> %r
}
