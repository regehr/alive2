; speculatable doesn't imply willreturn: @f may loop forever without UB,
; so the call can't be hoisted
; ERROR: Source is more defined than target
declare noundef i32 @f(i32) memory(none) speculatable

define i32 @src(i32 %x, i1 %c) willreturn {
  br i1 %c, label %t, label %e
t:
  %a = call i32 @f(i32 %x)
  ret i32 %a
e:
  ret i32 0
}

define i32 @tgt(i32 %x, i1 %c) willreturn {
  %a = call i32 @f(i32 %x)
  %r = select i1 %c, i32 %a, i32 0
  ret i32 %r
}
