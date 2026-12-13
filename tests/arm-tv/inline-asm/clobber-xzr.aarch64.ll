; a clobber of the zero register is harmless
define i64 @f(i64 %a) {
  %r = call i64 asm "mov $0, $1", "=r,r,~{xzr}"(i64 %a)
  ret i64 %r
}
