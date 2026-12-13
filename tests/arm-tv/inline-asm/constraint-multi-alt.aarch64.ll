; ERROR: inline asm: multiple alternative constraints are not supported
define i64 @f(i64 %a) {
  %r = call i64 asm "mov $0, $1", "=r|r,r|r"(i64 %a)
  ret i64 %r
}
