; f(undef) can be refined to f(freeze undef)
declare noundef i32 @f(i32) memory(none) speculatable willreturn nounwind

define i32 @src() {
  %a = call i32 @f(i32 undef)
  ret i32 %a
}

define i32 @tgt() {
  %u = freeze i32 undef
  %a = call i32 @f(i32 %u)
  ret i32 %a
}
