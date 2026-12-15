define bfloat @f(i1 %c, bfloat %a, bfloat %b) {
  %r = select i1 %c, bfloat %a, bfloat %b
  ret bfloat %r
}
