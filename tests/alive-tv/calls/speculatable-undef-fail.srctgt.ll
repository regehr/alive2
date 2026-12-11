; each use of undef may differ, so f(undef) - f(undef) need not be 0
; ERROR: Value mismatch
declare noundef i32 @f(i32) memory(none) speculatable willreturn nounwind

define i32 @src() {
  %u = freeze i32 undef
  %a = call i32 @f(i32 %u)
  %b = call i32 @f(i32 %u)
  %r = sub i32 %a, %b
  ret i32 %r
}

define i32 @tgt() {
  %a = call i32 @f(i32 undef)
  %b = call i32 @f(i32 undef)
  %r = sub i32 %a, %b
  ret i32 %r
}
