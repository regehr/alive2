; align + noundef: the pointer must be aligned even if the length is zero.

define void @src(ptr %p) {
  ret void
}

define void @tgt(ptr %p) {
  call void @llvm.memset.p0.i64(ptr noundef align 8 %p, i8 0, i64 0, i1 false)
  ret void
}

declare void @llvm.memset.p0.i64(ptr, i8, i64, i1)

; ERROR: Source is more defined than target
