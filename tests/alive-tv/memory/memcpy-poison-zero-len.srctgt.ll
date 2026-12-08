; Issue #1402: a zero-length memcpy/memmove/memset is a no-op modulo
; argument attributes, so poison/undef/unaligned pointers are fine.

define void @src(ptr %p) {
  ret void
}

define void @tgt(ptr %p) {
  call void @llvm.memcpy.p0.p0.i64(ptr poison, ptr poison, i64 0, i1 false)
  call void @llvm.memcpy.p0.p0.i64(ptr align 8 undef, ptr align 8 %p, i64 0, i1 false)
  call void @llvm.memcpy.inline.p0.p0.i64(ptr poison, ptr poison, i64 0, i1 false)
  call void @llvm.memmove.p0.p0.i64(ptr poison, ptr poison, i64 0, i1 false)
  call void @llvm.memset.p0.i64(ptr poison, i8 0, i64 0, i1 false)
  call void @llvm.memset.p0.i64(ptr align 16 %p, i8 0, i64 0, i1 false)
  call void @llvm.memset.inline.p0.i64(ptr poison, i8 0, i64 0, i1 false)
  tail call void @llvm.memcpy.p0.p0.i64(ptr poison, ptr poison, i64 0, i1 false)
  tail call void @llvm.memset.p0.i64(ptr poison, i8 0, i64 0, i1 false)
  ret void
}

declare void @llvm.memcpy.p0.p0.i64(ptr, ptr, i64, i1)
declare void @llvm.memcpy.inline.p0.p0.i64(ptr, ptr, i64, i1)
declare void @llvm.memmove.p0.p0.i64(ptr, ptr, i64, i1)
declare void @llvm.memset.p0.i64(ptr, i8, i64, i1)
declare void @llvm.memset.inline.p0.i64(ptr, i8, i64, i1)
