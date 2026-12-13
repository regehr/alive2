; M and N also accept values that aren't logical immediates but that a
; single movz or movn can make
define i64 @f() {
  %a = call i32 asm "mov ${0:w}, $1", "=r,M"(i32 305397760)
  %b = call i32 asm "mov ${0:w}, $1", "=r,M"(i32 -305397761)
  %c = call i64 asm "mov $0, $1", "=r,N"(i64 20014547599360)
  %d = call i64 asm "mov $0, $1", "=r,N"(i64 -20014547599361)
  %a64 = zext i32 %a to i64
  %b64 = zext i32 %b to i64
  %s1 = add i64 %a64, %b64
  %s2 = add i64 %s1, %c
  %s3 = add i64 %s2, %d
  ret i64 %s3
}
