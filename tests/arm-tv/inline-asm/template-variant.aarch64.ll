; only the first variant is used
define i64 @f(i64 %a) {
  %r = call i64 asm "$(add $0, $1, #1$|bogus$|bogus2$)", "=r,r"(i64 %a)
  ret i64 %r
}
