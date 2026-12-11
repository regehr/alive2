; ERROR: Target is more poisonous than source
declare i32 @f(i32) memory(none) speculatable willreturn nounwind

define i32 @src(i32 %x) {
  %a = call i32 @f(i32 %x)
  ret i32 %a
}

define i32 @tgt(i32 %x) {
  ret i32 poison
}
