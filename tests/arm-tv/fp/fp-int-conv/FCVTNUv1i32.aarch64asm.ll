; CHECK: 1 correct transformations
define i32 @f(float %x) {
  %r = call float @llvm.roundeven.f32(float %x)
  %i = call i32 @llvm.fptoui.sat.i32.f32(float %r)
  ret i32 %i
}
declare float @llvm.roundeven.f32(float)
declare i32 @llvm.fptoui.sat.i32.f32(float)
