define double @f(double %0, double %1) {
  %3 = call double @llvm.maximumnum.f64(double %0, double %1)
  ret double %3
}
