; CHECK: 1 correct transformations
; TEST-ARGS: -smt-to=60000
define double @f(i64 %x) {
  %c = uitofp i64 %x to double
  %r = fmul double %c, 0x3BF0000000000000
  ret double %r
}
