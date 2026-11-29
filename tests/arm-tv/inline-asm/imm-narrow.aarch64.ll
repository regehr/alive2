; I/K/L/M/N zero-extend narrow integer constants to 64 bits.
define i64 @f() {
  %a = call i64 asm "mov $0, $1", "=r,I"(i8 -1)
  %b = call i64 asm "mov $0, $1", "=r,K"(i8 -1)
  %c = call i64 asm "mov $0, $1", "=r,L"(i8 -1)
  %d = call i64 asm "mov $0, $1", "=r,M"(i8 -1)
  %e = call i64 asm "mov $0, $1", "=r,N"(i8 -1)
  %ab = add i64 %a, %b
  %cd = add i64 %c, %d
  %abcd = add i64 %ab, %cd
  %r = add i64 %abcd, %e
  ret i64 %r
}
