; CHECK: 1 correct transformations

; The merged call to @g gets line 0, which must not name the first
; source instruction: here that is a call to @h, whose memory(none)
; would be copied onto the lifted call to @g.
declare void @h()
declare void @g(ptr)
define void @f(i1 %c, ptr %a, ptr %b) {
  call void @h() memory(none)
  br i1 %c, label %x, label %y
x:
  call void @g(ptr %a)
  br label %e
y:
  call void @g(ptr %b)
  br label %e
e:
  ret void
}
