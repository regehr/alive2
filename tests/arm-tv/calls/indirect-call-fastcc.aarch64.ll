; fastcc lowers like C on AArch64, so an indirect call using it is
; supported, as a direct one is
define i64 @f(ptr %p, i64 %x) {
  %r = call fastcc i64 %p(i64 %x)
  %s = add i64 %r, %x
  ret i64 %s
}
