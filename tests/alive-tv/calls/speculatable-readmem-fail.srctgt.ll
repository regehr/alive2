; a speculatable call that reads memory is not a function of its arguments
; alone, so it is not modeled as one
; ERROR: Source is more defined than target
declare noundef i32 @f(i32) memory(read) speculatable willreturn nounwind

define i32 @src(i32 %x) {
  ret i32 0
}

define i32 @tgt(i32 %x) {
  %a = call i32 @f(i32 %x)
  %b = call i32 @f(i32 %x)
  %r = sub i32 %a, %b
  ret i32 %r
}
