; CHECK: 1 correct transformations
define i64 @f(double %x) {
  %i = call i64 @llvm.fptoui.sat.i64.f64(double %x)
  ret i64 %i
}
declare i64 @llvm.fptoui.sat.i64.f64(double)
