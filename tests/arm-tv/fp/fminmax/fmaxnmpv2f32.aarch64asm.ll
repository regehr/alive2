; CHECK: 1 correct

define <2 x float> @f(<2 x float> %a, <2 x float> %b) {
  %e = shufflevector <2 x float> %a, <2 x float> %b, <2 x i32> <i32 0, i32 2>
  %o = shufflevector <2 x float> %a, <2 x float> %b, <2 x i32> <i32 1, i32 3>
  %r = call <2 x float> @llvm.maxnum.v2f32(<2 x float> %e, <2 x float> %o)
  ret <2 x float> %r
}
