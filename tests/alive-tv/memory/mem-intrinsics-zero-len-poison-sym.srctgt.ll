; Poison pointers are only UB if the length is non-zero, and a zero-length
; memcpy/memmove/memset accesses no memory.

define void @src(i64 %n) memory(none) {
  %c = icmp eq i64 %n, 0
  call void @llvm.assume(i1 %c)
  ret void
}

define void @tgt(i64 %n) memory(none) {
  call void @llvm.memcpy.p0.p0.i64(ptr poison, ptr poison, i64 %n, i1 false)
  call void @llvm.memmove.p0.p0.i64(ptr poison, ptr poison, i64 %n, i1 false)
  call void @llvm.memset.p0.i64(ptr poison, i8 0, i64 %n, i1 false)
  ret void
}

declare void @llvm.assume(i1)
declare void @llvm.memcpy.p0.p0.i64(ptr, ptr, i64, i1)
declare void @llvm.memmove.p0.p0.i64(ptr, ptr, i64, i1)
declare void @llvm.memset.p0.i64(ptr, i8, i64, i1)
