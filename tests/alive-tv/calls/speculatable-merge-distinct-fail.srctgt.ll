; 2 -> 1 is wrong when the arguments differ
; ERROR: Value mismatch
declare noundef i32 @f(i32) memory(none) speculatable willreturn nounwind

define i32 @src(i32 noundef %x, i32 noundef %y) {
  %a = call i32 @f(i32 %x)
  %b = call i32 @f(i32 %y)
  %r = add i32 %a, %b
  ret i32 %r
}

define i32 @tgt(i32 noundef %x, i32 noundef %y) {
  %a = call i32 @f(i32 %x)
  %r = mul i32 %a, 2
  ret i32 %r
}
