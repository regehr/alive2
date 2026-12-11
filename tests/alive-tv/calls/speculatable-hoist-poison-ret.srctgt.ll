; without noundef on the return value, the result may be poison; hoisting
; is still fine
declare i32 @f(i32) memory(none) speculatable willreturn nounwind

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
