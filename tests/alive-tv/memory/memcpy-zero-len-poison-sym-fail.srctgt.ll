; A poison pointer is UB if the length may be non-zero.

define void @src(i64 %n) {
  ret void
}

define void @tgt(i64 %n) {
  call void @llvm.memcpy.p0.p0.i64(ptr poison, ptr poison, i64 %n, i1 false)
  ret void
}

declare void @llvm.memcpy.p0.p0.i64(ptr, ptr, i64, i1)

; ERROR: Source is more defined than target
