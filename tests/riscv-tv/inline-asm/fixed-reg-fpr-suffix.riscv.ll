; an FPR pinned by LLVM's register name, with its _d suffix
define double @f(double %a) {
  %r = call double asm "fadd.d $0, $1, $1", "=f,{f10_d}"(double %a)
  ret double %r
}
