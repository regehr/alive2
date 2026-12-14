define half @f(half %a) {
  %r = call half asm "mov ${0:w}, ${1:w}", "=r,r"(half %a)
  ret half %r
}
