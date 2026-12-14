; noundef on the return value may be dropped from a call site
declare i32 @f(i32) memory(none) speculatable willreturn nounwind

define i32 @src(i32 %x) {
  %a = call noundef i32 @f(i32 %x)
  ret i32 %a
}

define i32 @tgt(i32 %x) {
  %a = call i32 @f(i32 %x)
  ret i32 %a
}
