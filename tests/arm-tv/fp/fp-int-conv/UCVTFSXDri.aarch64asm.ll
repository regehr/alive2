; CHECK: 1 correct transformations
define double @f(i64 %x) {
  %c = uitofp i64 %x to double
  %r = fmul double %c, 0x3FC0000000000000
  ret double %r
}
