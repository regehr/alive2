; CHECK: 1 correct transformations

; Tail merging leaves one call to @g for both arms; the merged call
; has no line of its own, so the source call is found by its callee.
declare void @g(i64)
define void @f(i1 %c, i64 %a, i64 %b) {
  br i1 %c, label %x, label %y
x:
  call void @g(i64 %a)
  br label %e
y:
  call void @g(i64 %b)
  br label %e
e:
  ret void
}
