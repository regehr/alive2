; the asm spills its input to the stack and reloads it, restoring sp
define i64 @f(i64 %a, i64 %b) {
  %x = mul i64 %a, %b
  %r = call i64 asm "sub sp, sp, #16\0Astr $1, [sp, #8]\0Aldr $0, [sp, #8]\0Aadd sp, sp, #16", "=r,r"(i64 %x)
  %y = add i64 %r, %a
  ret i64 %y
}
