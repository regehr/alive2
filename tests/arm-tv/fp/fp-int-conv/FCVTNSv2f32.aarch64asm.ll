; CHECK: 1 correct transformations
define <2 x i32> @f(<2 x float> %x) {
  %r = call <2 x float> @llvm.roundeven.v2f32(<2 x float> %x)
  %i = call <2 x i32> @llvm.fptosi.sat.v2i32.v2f32(<2 x float> %r)
  ret <2 x i32> %i
}
declare <2 x float> @llvm.roundeven.v2f32(<2 x float>)
declare <2 x i32> @llvm.fptosi.sat.v2i32.v2f32(<2 x float>)
