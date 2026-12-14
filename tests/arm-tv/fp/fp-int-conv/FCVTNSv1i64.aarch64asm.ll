; CHECK: 1 correct transformations
define i64 @f(double %x) {
  %r = call double @llvm.roundeven.f64(double %x)
  %i = call i64 @llvm.fptosi.sat.i64.f64(double %r)
  ret i64 %i
}
declare double @llvm.roundeven.f64(double)
declare i64 @llvm.fptosi.sat.i64.f64(double)
