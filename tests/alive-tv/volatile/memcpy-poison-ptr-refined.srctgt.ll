; A volatile memcpy of 0 bytes may take poison pointers, and poison can be
; refined into any pointer.
define void @src(ptr %q) {
  call void @llvm.memcpy.p0.p0.i64(ptr poison, ptr poison, i64 0, i1 true)
  ret void
}

define void @tgt(ptr %q) {
  call void @llvm.memcpy.p0.p0.i64(ptr %q, ptr %q, i64 0, i1 true)
  ret void
}
