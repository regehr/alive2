; ERROR: stack probing not supported

define i64 @f(i64 %a) "probe-stack"="inline-asm" {
  %r = add i64 %a, 1
  ret i64 %r
}
