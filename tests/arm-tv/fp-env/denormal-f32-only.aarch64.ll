; ERROR: only the IEEE denormal mode is supported
; only float flushes, but this function doesn't even use float
define double @f(double %x, double %y) denormal_fpenv(ieee, float: preservesign) {
  %r = fadd double %x, %y
  ret double %r
}
