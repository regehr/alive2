; ERROR: save-restore not supported

define i64 @f(i64 %a) "target-features"="+save-restore" {
  %r = add i64 %a, 1
  ret i64 %r
}
