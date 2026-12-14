define half @f(float %a) {
  %r = fptrunc float %a to half
  ret half %r
}
