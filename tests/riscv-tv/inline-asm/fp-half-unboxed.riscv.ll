; ERROR: Source function is always UB
;
; fadd.s leaves a single-precision result in a half output, which is then
; not NaN-boxed as a half. That makes the source UB.
define half @f(half %a, half %b) {
  %r = call half asm "fadd.s $0, $1, $2", "=f,f,f"(half %a, half %b)
  ret half %r
}
