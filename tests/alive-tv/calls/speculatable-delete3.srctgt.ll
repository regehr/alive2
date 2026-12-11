; 3 -> 0: unused calls with different arguments can be deleted
declare noundef i32 @f(i32) memory(none) speculatable willreturn nounwind

define i32 @src(i32 noundef %x, i32 noundef %y) {
  %a = call i32 @f(i32 %x)
  %b = call i32 @f(i32 %y)
  %c = call i32 @f(i32 42)
  ret i32 0
}

define i32 @tgt(i32 noundef %x, i32 noundef %y) {
  ret i32 0
}
