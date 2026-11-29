; ERROR: patchable-function-entry not supported

define i64 @f(i64 %a) "patchable-function-entry"="2" {
  %r = add i64 %a, 1
  ret i64 %r
}
