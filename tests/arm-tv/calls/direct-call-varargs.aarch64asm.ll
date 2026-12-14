; ERROR: varargs not supported
; the source makes only an indirect call, so it might be the call to h
declare void @h(i32, ...)
define void @f(ptr %p) {
  call void %p()
  ret void
}
