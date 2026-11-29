; J and generic i/n constraints sign-extend non-boolean constants.
define i64 @f() {
  %a = call i64 asm "mov $0, $1", "=r,J"(i8 -1)
  %b = call i64 asm "mov $0, $1", "=r,i"(i8 -1)
  %c = call i64 asm "mov $0, $1", "=r,n"(i8 -1)
  %ab = add i64 %a, %b
  %r = add i64 %ab, %c
  ret i64 %r
}
