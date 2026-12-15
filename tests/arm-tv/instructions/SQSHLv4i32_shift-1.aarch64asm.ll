define <4 x i32> @f(<4 x i32> %a) {
  %r = call <4 x i32> @llvm.sshl.sat.v4i32(<4 x i32> %a, <4 x i32> splat (i32 3))
  ret <4 x i32> %r
}
