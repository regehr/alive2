define void @src(ptr %d, ptr %s, i64 %n) {
  call void @llvm.memmove.p0.p0.i64(ptr %d, ptr %s, i64 %n, i1 true)
  call void @llvm.memset.p0.i64(ptr %d, i8 1, i64 %n, i1 true)
  ret void
}

define void @tgt(ptr %d, ptr %s, i64 %n) {
  call void @llvm.memmove.p0.p0.i64(ptr %d, ptr %s, i64 %n, i1 true)
  call void @llvm.memset.p0.i64(ptr %d, i8 1, i64 %n, i1 true)
  ret void
}
