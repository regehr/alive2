; o, an offsettable memory operand, is selected exactly like m
define i64 @f(ptr %p) {
  %r = call i64 asm "ldr $0, $1", "=r,*o"(ptr elementtype(i64) %p)
  ret i64 %r
}
