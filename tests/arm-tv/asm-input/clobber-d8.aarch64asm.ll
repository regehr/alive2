; CHECK: 1 incorrect
; the asm clobbers d8, whose low 64 bits are callee-saved

define double @f(double %x) {
  ret double %x
}
