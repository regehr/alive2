; ERROR: llvm.debugtrap not supported

define void @f() {
  call void @llvm.debugtrap()
  ret void
}
