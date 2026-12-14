define float @f(bfloat %a) {
  %r = fpext bfloat %a to float
  ret float %r
}
