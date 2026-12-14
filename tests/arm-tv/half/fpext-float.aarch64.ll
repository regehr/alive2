define float @f(half %a) {
  %r = fpext half %a to float
  ret float %r
}
