define bfloat @f(bfloat %a) {
  %r = call bfloat asm "fmov ${0:s}, ${1:s}", "=w,w"(bfloat %a)
  ret bfloat %r
}
