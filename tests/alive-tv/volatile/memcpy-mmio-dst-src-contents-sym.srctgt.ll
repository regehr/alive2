; Like memcpy-mmio-dst-src-contents, but with a symbolic length.
define void @src(ptr %buf, i64 %n) {
  store i8 1, ptr %buf
  call void @llvm.memcpy.p0.p0.i64(ptr null, ptr %buf, i64 %n, i1 true)
  store i8 3, ptr %buf
  ret void
}

define void @tgt(ptr %buf, i64 %n) {
  store i8 2, ptr %buf
  call void @llvm.memcpy.p0.p0.i64(ptr null, ptr %buf, i64 %n, i1 true)
  store i8 3, ptr %buf
  ret void
}

; ERROR: Source is more defined than target
