; CHECK: ERROR: calls to a symbol plus an offset are not supported

declare void @ext()

define void @f() {
  call void @ext()
  ret void
}
