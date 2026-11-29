; a memory input operand, printed as [xN]
define i64 @f(ptr %p) {
  %r = call i64 asm "ldr $0, $1", "=r,*Q"(ptr elementtype(i64) %p)
  ret i64 %r
}
