define half @f(double %a) {
  %r = fptrunc double %a to half
  ret half %r
}
