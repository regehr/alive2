; CHECK: 1 correct transformations
define <4 x i32> @f(<4 x float> %x) {
  %i = call <4 x i32> @llvm.fptosi.sat.v4i32.v4f32(<4 x float> %x)
  ret <4 x i32> %i
}
declare <4 x i32> @llvm.fptosi.sat.v4i32.v4f32(<4 x float>)
