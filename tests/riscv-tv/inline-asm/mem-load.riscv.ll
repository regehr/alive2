; a memory input operand
define i64 @f(ptr %p) {
  %r = call i64 asm "ld $0, $1", "=r,*m"(ptr elementtype(i64) %p)
  ret i64 %r
}
