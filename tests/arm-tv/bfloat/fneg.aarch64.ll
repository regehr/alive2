define bfloat @f(bfloat %a) {
  %r = fneg bfloat %a
  ret bfloat %r
}
