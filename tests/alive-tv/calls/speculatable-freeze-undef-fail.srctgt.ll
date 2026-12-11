; but not the other way: f may observe its argument more than once
; ERROR: Value mismatch
declare noundef i32 @f(i32) memory(none) speculatable willreturn nounwind

define i32 @src() {
  %u = freeze i32 undef
  %a = call i32 @f(i32 %u)
  ret i32 %a
}

define i32 @tgt() {
  %a = call i32 @f(i32 undef)
  ret i32 %a
}
