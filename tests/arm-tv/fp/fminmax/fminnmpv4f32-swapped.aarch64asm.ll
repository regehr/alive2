; CHECK: 1 incorrect

define <4 x float> @f(<4 x float> %a, <4 x float> %b) {
  %e = shufflevector <4 x float> %a, <4 x float> %b, <4 x i32> <i32 0, i32 2, i32 4, i32 6>
  %o = shufflevector <4 x float> %a, <4 x float> %b, <4 x i32> <i32 1, i32 3, i32 5, i32 7>
  %r = call <4 x float> @llvm.minnum.v4f32(<4 x float> %e, <4 x float> %o)
  ret <4 x float> %r
}
