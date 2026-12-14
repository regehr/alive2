; CHECK: 1 correct transformations
define i64 @f(float %x) {
  %m = fmul float %x, 0x4060000000000000
  %i = call i64 @llvm.fptosi.sat.i64.f32(float %m)
  ret i64 %i
}
declare i64 @llvm.fptosi.sat.i64.f32(float)
