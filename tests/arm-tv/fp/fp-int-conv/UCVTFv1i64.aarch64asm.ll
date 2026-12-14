; CHECK: 1 correct transformations
define double @f(i64 %x) {
  %r = uitofp i64 %x to double
  ret double %r
}
