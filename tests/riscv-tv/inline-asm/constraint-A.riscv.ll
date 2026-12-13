; A: an address in a register, selected like m
define i64 @f(ptr %p) {
  %r = call i64 asm "ld $0, $1", "=r,*A"(ptr elementtype(i64) %p)
  ret i64 %r
}
