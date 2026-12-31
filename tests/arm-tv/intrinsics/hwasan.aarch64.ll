; ERROR: llvm.hwasan intrinsics not supported
define void @f(ptr %p) {
  call void @llvm.hwasan.check.memaccess.shortgranules(ptr null, ptr %p, i32 0)
  ret void
}
