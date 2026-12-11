; 1 -> 3: equal arguments give equal results
declare noundef i32 @f(i32) memory(none) speculatable willreturn nounwind

define i32 @src(i32 noundef %x) {
  %a = call i32 @f(i32 %x)
  %r = mul i32 %a, 3
  ret i32 %r
}

define i32 @tgt(i32 noundef %x) {
  %a = call i32 @f(i32 %x)
  %b = call i32 @f(i32 %x)
  %c = call i32 @f(i32 %x)
  %s = add i32 %a, %b
  %r = add i32 %s, %c
  ret i32 %r
}
