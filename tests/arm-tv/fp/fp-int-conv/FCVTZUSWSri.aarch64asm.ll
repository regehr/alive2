; CHECK: 1 correct transformations
define i32 @f(float %x) {
  %m = fmul float %x, 0x4060000000000000
  %i = call i32 @llvm.fptoui.sat.i32.f32(float %m)
  ret i32 %i
}
declare i32 @llvm.fptoui.sat.i32.f32(float)
