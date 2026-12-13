; fmadd d0, d0, d2, d1 computes d0 * d2 + d1 with a single rounding.
;
; Z3 can't decide a double-precision fma in reasonable time, even with a
; constant operand, so this only checks the shape of the lifted code. Drop
; the TEST-ARGS and CHECK lines to verify it properly, given a long timeout.
; TEST-ARGS: -skip-verification
; CHECK: @llvm.fma.f64(double %0, double 2.000000e+00, double %1)
define double @f(double %a, double %b) {
  %r = call double @llvm.fma.f64(double %a, double 2.0, double %b)
  ret double %r
}
