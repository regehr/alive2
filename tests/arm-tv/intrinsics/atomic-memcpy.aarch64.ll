; ERROR: atomic intrinsics not supported
define void @f(ptr %d, ptr %s) {
  call void @llvm.memcpy.element.unordered.atomic.p0.p0.i64(ptr align 4 %d, ptr align 4 %s, i64 16, i32 4)
  ret void
}
