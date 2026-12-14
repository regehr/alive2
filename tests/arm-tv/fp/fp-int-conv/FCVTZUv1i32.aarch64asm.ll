; CHECK: 1 correct transformations
define i32 @f(float %x) {
  %i = call i32 @llvm.fptoui.sat.i32.f32(float %x)
  ret i32 %i
}
declare i32 @llvm.fptoui.sat.i32.f32(float)
