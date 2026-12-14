; CHECK: ERROR: debug info doesn't identify the source call of an indirect call, and it may have come from the direct call to g
declare void @g()
define void @f(ptr %p) {
  call void @g()
  call void %p()
  ret void
}
