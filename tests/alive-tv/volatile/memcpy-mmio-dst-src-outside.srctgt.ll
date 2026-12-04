; A volatile memcpy only observes the bytes it reads.
define void @src() {
  %buf = alloca i64
  store i64 1, ptr %buf
  call void @llvm.memcpy.p0.p0.i64(ptr null, ptr %buf, i64 4, i1 true)
  ret void
}

define void @tgt() {
  %buf = alloca i64
  store i64 4294967297, ptr %buf
  call void @llvm.memcpy.p0.p0.i64(ptr null, ptr %buf, i64 4, i1 true)
  ret void
}
