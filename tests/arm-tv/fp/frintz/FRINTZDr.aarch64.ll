define double @f(double %x) {
  %r = call double @llvm.trunc.f64(double %x)
  ret double %r
}
