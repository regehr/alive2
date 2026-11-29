; a half output written with a wider move stays NaN-boxed
define half @f(half %a) {
  %r = call half asm "fmv.s $0, $1", "=f,f"(half %a)
  ret half %r
}
