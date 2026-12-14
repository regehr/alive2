; CHECK: 1 correct transformations
define <2 x i32> @f(<2 x float> %x) {
  %m = fmul <2 x float> %x, splat (float 0x41C0000000000000)
  %i = call <2 x i32> @llvm.fptosi.sat.v2i32.v2f32(<2 x float> %m)
  ret <2 x i32> %i
}
declare <2 x i32> @llvm.fptosi.sat.v2i32.v2f32(<2 x float>)
