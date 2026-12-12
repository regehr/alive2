; CHECK: 1 correct transformations

; The call site's memory(none) has to reach the lifted call.
declare void @h()
declare void @g(ptr)
define void @f(ptr %a) {
  call void @h() memory(none)
  call void @g(ptr %a)
  ret void
}
