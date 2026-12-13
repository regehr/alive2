; v means nothing on AArch64, so r is used
define i64 @f(i64 %a) {
  %r = call i64 asm "mov $0, $1", "=r,vr"(i64 %a)
  ret i64 %r
}
