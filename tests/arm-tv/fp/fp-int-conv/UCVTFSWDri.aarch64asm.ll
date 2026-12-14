; CHECK: 1 correct transformations
define double @f(i32 %x) {
  %c = uitofp i32 %x to double
  %r = fmul double %c, 0x3FC0000000000000
  ret double %r
}
