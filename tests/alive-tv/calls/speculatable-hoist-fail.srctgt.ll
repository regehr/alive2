; without speculatable, the call may have UB for this argument
; ERROR: Source is more defined than target
declare noundef i32 @f(i32) memory(none) willreturn nounwind

define i32 @src(i32 %x, i1 %c) {
  br i1 %c, label %t, label %e
t:
  %a = call i32 @f(i32 %x)
  ret i32 %a
e:
  ret i32 0
}

define i32 @tgt(i32 %x, i1 %c) {
  %a = call i32 @f(i32 %x)
  %r = select i1 %c, i32 %a, i32 0
  ret i32 %r
}
