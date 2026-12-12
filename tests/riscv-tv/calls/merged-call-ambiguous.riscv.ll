; CHECK: ERROR: debug info doesn't identify the source call of a call to g
; CHECK-NOT: Transformation seems to be correct!

; The merged call to @g could have come from either source call, and
; they disagree about extending the argument, so lifting must stop.
declare void @g(i8)
define void @f(i1 %c, i8 %a, i8 %b) {
  br i1 %c, label %x, label %y
x:
  call void @g(i8 signext %a)
  br label %e
y:
  call void @g(i8 %b)
  br label %e
e:
  ret void
}
