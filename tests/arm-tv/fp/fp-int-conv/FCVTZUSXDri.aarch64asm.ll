; CHECK: 1 correct transformations
define i64 @f(double %x) {
  %m = fmul double %x, 0x43E0000000000000
  %i = call i64 @llvm.fptoui.sat.i64.f64(double %m)
  ret i64 %i
}
declare i64 @llvm.fptoui.sat.i64.f64(double)
