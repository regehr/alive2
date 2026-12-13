; an FPR pinned by its ABI name
define double @f(double %a) {
  %r = call double asm "fadd.d $0, $1, $1", "=f,{fa0}"(double %a)
  ret double %r
}
