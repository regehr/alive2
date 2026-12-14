declare bfloat @g(bfloat, bfloat)
define bfloat @f(bfloat %a, bfloat %b) {
  %r = call bfloat @g(bfloat %b, bfloat %a)
  ret bfloat %r
}
