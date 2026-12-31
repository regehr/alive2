; ERROR: varargs not supported
; a call to a variadic function through a non-variadic type
; a call whose type does not match the variadic callee
declare void @g(i32, ...)
define void @f() {
  call void (i64) @g(i64 1)
  ret void
}
