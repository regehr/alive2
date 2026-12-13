; llc merges these into one call: sincos(x, &s, &c)

define double @f(double %x) {
  %s = call double @llvm.sin.f64(double %x)
  %c = call double @llvm.cos.f64(double %x)
  %r = fsub double %s, %c
  ret double %r
}
