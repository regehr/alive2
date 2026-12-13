; llc rejects this too, so the target is given as assembly
; ERROR: inline asm: the x constraint needs a 128-bit value
define double @f(double %a) {
  %r = call double asm "fmov ${0:d}, ${1:d}", "=w,x"(double %a)
  ret double %r
}
