; ERROR: varargs not supported
declare void @g(i32, ...)
define void @f() {
  call void (i32, ...) @g(i32 1, i32 2)
  ret void
}
