; ERROR: fentry-call not supported

define i64 @f(i64 %a) "fentry-call"="true" {
  %r = add i64 %a, 1
  ret i64 %r
}
