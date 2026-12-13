define double @f(double %x) {
  %r = call double @llvm.roundeven.f64(double %x)
  ret double %r
}
