; immediate operands
define i64 @f(i64 %a) {
  %r = call i64 asm "addi $0, $1, $2\0Aslli $0, $0, $3", "=r,r,I,K"(i64 %a, i64 -5, i64 3)
  ret i64 %r
}
