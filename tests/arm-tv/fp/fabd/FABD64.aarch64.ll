define double @f(double %a, double %b) {
  %d = fsub double %a, %b
  %r = call double @llvm.fabs.f64(double %d)
  ret double %r
}
