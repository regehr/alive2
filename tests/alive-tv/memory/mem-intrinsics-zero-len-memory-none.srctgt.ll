; A zero-length memcpy/memset accesses no memory.

define void @src(ptr %p, ptr %q) memory(none) {
  ret void
}

define void @tgt(ptr %p, ptr %q) memory(none) {
  call void @llvm.memcpy.p0.p0.i64(ptr %p, ptr %q, i64 0, i1 false)
  call void @llvm.memset.p0.i64(ptr %p, i8 0, i64 0, i1 false)
  ret void
}

declare void @llvm.memcpy.p0.p0.i64(ptr, ptr, i64, i1)
declare void @llvm.memset.p0.i64(ptr, i8, i64, i1)
