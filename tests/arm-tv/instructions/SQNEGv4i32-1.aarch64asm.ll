define <4 x i32> @f(<4 x i32> %a) {
  %r = call <4 x i32> @llvm.ssub.sat.v4i32(<4 x i32> zeroinitializer, <4 x i32> %a)
  ret <4 x i32> %r
}
