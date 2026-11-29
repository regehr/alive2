; a register-only asm in the middle of other computation
define i64 @f(i64 %a, i64 %b) {
  %x = mul i64 %a, 3
  %r = call i64 asm "add $0, $1, $2", "=r,r,r"(i64 %x, i64 %b)
  %y = add i64 %r, %a
  ret i64 %y
}
