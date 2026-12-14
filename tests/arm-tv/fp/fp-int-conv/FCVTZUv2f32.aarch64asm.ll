; CHECK: 1 correct transformations
define <2 x i32> @f(<2 x float> %x) {
  %i = call <2 x i32> @llvm.fptoui.sat.v2i32.v2f32(<2 x float> %x)
  ret <2 x i32> %i
}
declare <2 x i32> @llvm.fptoui.sat.v2i32.v2f32(<2 x float>)
