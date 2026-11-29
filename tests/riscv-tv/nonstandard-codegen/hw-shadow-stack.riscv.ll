; ERROR: hw-shadow-stack not supported

define i64 @f(i64 %a) "hw-shadow-stack" {
  %r = add i64 %a, 1
  ret i64 %r
}
