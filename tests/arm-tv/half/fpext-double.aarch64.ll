define double @f(half %a) {
  %r = fpext half %a to double
  ret double %r
}
