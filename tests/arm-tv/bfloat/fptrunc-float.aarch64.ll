define bfloat @f(float %a) {
  %r = fptrunc float %a to bfloat
  ret bfloat %r
}
