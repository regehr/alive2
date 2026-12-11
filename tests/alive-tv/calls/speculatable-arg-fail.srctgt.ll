; ERROR: Value mismatch
declare noundef i32 @f(i32) memory(none) speculatable willreturn nounwind

define i32 @src(i32 %x) {
  %a = call i32 @f(i32 %x)
  ret i32 %a
}

define i32 @tgt(i32 %x) {
  %y = add i32 %x, 1
  %a = call i32 @f(i32 %y)
  ret i32 %a
}
