; CHECK: 1 correct transformations
define i64 @f(float %x) {
  %r = call float @llvm.roundeven.f32(float %x)
  %i = call i64 @llvm.fptoui.sat.i64.f32(float %r)
  ret i64 %i
}
declare float @llvm.roundeven.f32(float)
declare i64 @llvm.fptoui.sat.i64.f32(float)
