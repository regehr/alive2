; ERROR: inline asm: tied operands of different types are not supported
define i64 @f(i32 %a) {
  %r = call i64 asm "mov $0, $0", "=r,0"(i32 %a)
  ret i64 %r
}
