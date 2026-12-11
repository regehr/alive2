; a speculatable call may be introduced with an argument the source never
; uses
declare noundef i32 @f(i32) memory(none) speculatable willreturn nounwind

define i32 @src(i32 %x) {
  ret i32 0
}

define i32 @tgt(i32 %x) {
  %a = call i32 @f(i32 %x)
  %b = sub i32 %a, %a
  ret i32 %b
}
