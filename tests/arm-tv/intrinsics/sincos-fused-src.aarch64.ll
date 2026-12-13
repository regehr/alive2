; llvm.sincos, as InstCombine leaves it, is lowered to a call to sincos

define double @f(double %x) {
  %sc = call { double, double } @llvm.sincos.f64(double %x)
  %s = extractvalue { double, double } %sc, 0
  %c = extractvalue { double, double } %sc, 1
  %r = fsub double %s, %c
  ret double %r
}
