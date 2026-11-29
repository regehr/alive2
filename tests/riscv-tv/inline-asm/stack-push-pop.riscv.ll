; the asm spills its input to the stack and reloads it, restoring sp
define i64 @f(i64 %a, i64 %b) {
  %x = mul i64 %a, %b
  %r = call i64 asm "addi sp, sp, -16\0Asd $1, 8(sp)\0Ald $0, 8(sp)\0Aaddi sp, sp, 16", "=r,r"(i64 %x)
  %y = add i64 %r, %a
  ret i64 %y
}
