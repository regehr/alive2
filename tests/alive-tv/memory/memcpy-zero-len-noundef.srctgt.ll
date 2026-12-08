; noundef makes a poison pointer UB even if the length is zero.

define void @src() {
  ret void
}

define void @tgt() {
  call void @llvm.memcpy.p0.p0.i64(ptr noundef poison, ptr poison, i64 0, i1 false)
  ret void
}

declare void @llvm.memcpy.p0.p0.i64(ptr, ptr, i64, i1)

; ERROR: Source is more defined than target
