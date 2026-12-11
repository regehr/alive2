; the result of one call is a single value, even if its argument is undef
declare noundef i32 @f(i32) memory(none) speculatable willreturn nounwind

define i32 @src() {
  ret i32 0
}

define i32 @tgt() {
  %a = call i32 @f(i32 undef)
  %r = sub i32 %a, %a
  ret i32 %r
}
