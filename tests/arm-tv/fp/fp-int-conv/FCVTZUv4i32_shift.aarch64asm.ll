; CHECK: 1 correct transformations
define <4 x i32> @f(<4 x float> %x) {
  %m = fmul <4 x float> %x, splat (float 0x41C0000000000000)
  %i = call <4 x i32> @llvm.fptoui.sat.v4i32.v4f32(<4 x float> %m)
  ret <4 x i32> %i
}
declare <4 x i32> @llvm.fptoui.sat.v4i32.v4f32(<4 x float>)
