define void @src() {
  %a = alloca [8 x i8]
  call void @llvm.memset.p0.i64(ptr %a, i8 0, i64 8, i1 true)
  ret void
}

define void @tgt() {
  ret void
}

; ERROR: Source and target don't have the same return domain
