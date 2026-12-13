; N prints a register's encoding
define i64 @f() {
  %r = call i64 asm "li $0, ${0:N}", "=r"()
  ret i64 %r
}
