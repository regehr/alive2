; reads the link register through its 32-bit name, w30
define i32 @f(i32 %a) {
  %r = add i32 %a, 1
  ret i32 %r
}
