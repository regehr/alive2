; CHECK: 1 incorrect transformations
; I lowers i8 -1 to 255, not -1.
define i64 @f() {
  %r = call i64 asm "mov $0, $1", "=r,I"(i8 -1)
  ret i64 %r
}
