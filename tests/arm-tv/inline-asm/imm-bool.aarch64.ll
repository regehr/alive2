; Generic i/n/X boolean immediates use ZeroOrOneBooleanContent.
define i64 @f() {
  %a = call i64 asm "mov $0, $1", "=r,i"(i1 true)
  %b = call i64 asm "mov $0, $1", "=r,n"(i1 true)
  %c = call i64 asm "mov $0, $1", "=r,X"(i1 true)
  %ab = add i64 %a, %b
  %r = add i64 %ab, %c
  ret i64 %r
}
