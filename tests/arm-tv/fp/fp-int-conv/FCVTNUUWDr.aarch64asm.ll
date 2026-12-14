; CHECK: 1 correct transformations
define i32 @f(double %x) {
  %r = call double @llvm.roundeven.f64(double %x)
  %i = call i32 @llvm.fptoui.sat.i32.f64(double %r)
  ret i32 %i
}
declare double @llvm.roundeven.f64(double)
declare i32 @llvm.fptoui.sat.i32.f64(double)
