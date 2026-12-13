; i prints nothing for a register and i for an immediate
define i64 @f(i64 %a, i64 %b) {
  %x = call i64 asm "add${2:i} $0, $1, $2", "=r,r,r"(i64 %a, i64 %b)
  %y = call i64 asm "add${2:i} $0, $1, $2", "=r,r,I"(i64 %x, i64 5)
  ret i64 %y
}
