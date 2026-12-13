; the generic c, a, n, and s modifiers on immediates
define i64 @f(i64 %a) {
  %r = call i64 asm "add $0, $1, #${2:c}\0Aadd $0, $0, #${2:a}\0Asub $0, $0, #${3:n}\0Aadd $0, $0, #${4:s}", "=r,r,I,J,I"(i64 %a, i64 3, i64 -5, i64 7)
  ret i64 %r
}
