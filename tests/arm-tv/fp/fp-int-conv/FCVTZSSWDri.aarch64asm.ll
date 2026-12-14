; CHECK: 1 correct transformations
define i32 @f(double %x) {
  %m = fmul double %x, 0x41E0000000000000
  %i = call i32 @llvm.fptosi.sat.i32.f64(double %m)
  ret i32 %i
}
declare i32 @llvm.fptosi.sat.i32.f64(double)
