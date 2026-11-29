; immediate operands: I is an add/sub immediate, K a 32-bit logical one
define i64 @f(i64 %a) {
  %r = call i64 asm "add $0, $1, $2\0Aand ${0:w}, ${0:w}, $3", "=r,r,I,K"(i64 %a, i64 4095, i64 255)
  ret i64 %r
}
