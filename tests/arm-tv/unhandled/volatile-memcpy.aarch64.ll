; ERROR: volatiles not supported
; a volatile memory intrinsic gets past llvm2alive, unlike a volatile load
define void @f(ptr %d, ptr %s) {
  call void @llvm.memcpy.p0.p0.i64(ptr %d, ptr %s, i64 8, i1 true)
  ret void
}
