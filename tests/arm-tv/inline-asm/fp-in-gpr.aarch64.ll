; a double can go in a GPR, as its bits
define double @f(double %a) {
  %r = call double asm "fmov $0, ${1:d}", "=r,w"(double %a)
  ret double %r
}
