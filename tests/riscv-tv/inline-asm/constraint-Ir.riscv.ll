; with alternatives within one constraint, an operand that isn't a
; constant skips I and takes r
define i64 @f(i64 %a, i64 %b) {
  %r = call i64 asm "add $0, $1, $2", "=r,r,Ir"(i64 %a, i64 %b)
  ret i64 %r
}
