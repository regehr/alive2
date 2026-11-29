; o, an offsettable memory operand, is selected exactly like m
define i32 @f(ptr %p) {
  %r = call i32 asm "lw $0, $1", "=r,*o"(ptr elementtype(i32) %p)
  ret i32 %r
}
