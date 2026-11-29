; X accepts any operand; we handle constants and symbols
define i64 @f(i64 %a) {
  %r = call i64 asm "add $0, $1, $2", "=r,r,X"(i64 %a, i64 2)
  ret i64 %r
}
