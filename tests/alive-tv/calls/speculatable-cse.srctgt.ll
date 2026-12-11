; calls with equal arguments return equal values
declare noundef i32 @f(i32) memory(none) speculatable willreturn nounwind

define i32 @src(i32 %x) {
  %a = call i32 @f(i32 %x)
  %b = call i32 @f(i32 %x)
  %r = sub i32 %a, %b
  ret i32 %r
}

define i32 @tgt(i32 %x) {
  ret i32 0
}
