; 1 -> 0: a call whose result is unused can be deleted
declare noundef i32 @f(i32) memory(none) speculatable willreturn nounwind

define i32 @src(i32 noundef %x) {
  %a = call i32 @f(i32 %x)
  ret i32 %x
}

define i32 @tgt(i32 noundef %x) {
  ret i32 %x
}
