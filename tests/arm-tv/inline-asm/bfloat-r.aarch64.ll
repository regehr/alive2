define bfloat @f(bfloat %a) {
  %r = call bfloat asm "mov ${0:w}, ${1:w}", "=r,r"(bfloat %a)
  ret bfloat %r
}
