; ERROR: shadowcallstack not supported

define i64 @f(i64 %a) shadowcallstack {
  %r = add i64 %a, 1
  ret i64 %r
}
