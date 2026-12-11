; 1 -> 3, but one call has a different argument
; ERROR: Value mismatch
declare noundef i32 @f(i32) memory(none) speculatable willreturn nounwind

define i32 @src(i32 noundef %x) {
  %a = call i32 @f(i32 %x)
  %r = mul i32 %a, 3
  ret i32 %r
}

define i32 @tgt(i32 noundef %x) {
  %y = add i32 %x, 1
  %a = call i32 @f(i32 %x)
  %b = call i32 @f(i32 %x)
  %c = call i32 @f(i32 %y)
  %s = add i32 %a, %b
  %r = add i32 %s, %c
  ret i32 %r
}
