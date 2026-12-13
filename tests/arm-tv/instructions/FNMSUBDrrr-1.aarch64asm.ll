; fnmsub computes n*m - a with a single rounding. m is a constant to
; keep the solver fast
define double @f(double %n, double %unused, double %a) {
  %na = fneg double %a
  %r = call double @llvm.fma.f64(double %n, double 2.0, double %na)
  ret double %r
}
