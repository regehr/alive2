define half @f(half %a) {
  %r = call half asm "fmov ${0:s}, ${1:s}", "=w,w"(half %a)
  ret half %r
}
