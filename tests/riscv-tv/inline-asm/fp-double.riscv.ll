; floating-point register operands
define double @f(double %a, double %b) {
  %r = call double asm "fadd.d $0, $1, $2", "=f,f,f"(double %a, double %b)
  ret double %r
}
