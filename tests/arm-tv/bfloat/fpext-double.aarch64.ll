define double @f(bfloat %a) {
  %r = fpext bfloat %a to double
  ret double %r
}
