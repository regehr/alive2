; CHECK: 1 correct transformations

; Tail merging leaves one indirect call for both arms.
define void @f(i1 %c, ptr %p, i64 %a, i64 %b) {
  br i1 %c, label %x, label %y
x:
  call void %p(i64 %a)
  br label %e
y:
  call void %p(i64 %b)
  br label %e
e:
  ret void
}
