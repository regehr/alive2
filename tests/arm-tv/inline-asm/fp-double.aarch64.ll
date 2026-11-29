; floating-point register operands, printed as D registers
define double @f(double %a, double %b) {
  %r = call double asm "fadd ${0:d}, ${1:d}, ${2:d}", "=w,w,w"(double %a, double %b)
  ret double %r
}
