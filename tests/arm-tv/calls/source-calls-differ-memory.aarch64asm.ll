; CHECK: ERROR: debug info doesn't identify the source call of a call to g, and the source calls it might have come from differ
; the assembly has no line info, and the source calls of g disagree about
; the memory attribute
declare void @g()
define void @f(i1 %c) {
  br i1 %c, label %a, label %b
a:
  call void @g() memory(none)
  ret void
b:
  call void @g()
  ret void
}
