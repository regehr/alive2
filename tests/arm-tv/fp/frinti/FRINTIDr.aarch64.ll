define double @f(double %x) {
  %r = call double @llvm.nearbyint.f64(double %x)
  ret double %r
}
