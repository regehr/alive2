; CHECK: ERROR: debug info doesn't identify the source call of a call to g, and the source calls it might have come from differ
; the assembly has no line info, and the source calls of g disagree about
; the call site type
declare void @g(i64)
define void @f(i1 %c, i64 %x) {
  br i1 %c, label %a, label %b
a:
  call void @g(i64 %x)
  ret void
b:
  call void (i32) @g(i32 0)
  ret void
}
