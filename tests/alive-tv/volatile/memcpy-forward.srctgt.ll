; A volatile memcpy to a non-constant global writes the copied bytes.
@g = global i32 1
@h = global i32 2

define i32 @src() {
  store i32 0, ptr @h
  call void @llvm.memcpy.p0.p0.i64(ptr @g, ptr @h, i64 4, i1 true)
  %v = load i32, ptr @g
  ret i32 %v
}

define i32 @tgt() {
  store i32 0, ptr @h
  call void @llvm.memcpy.p0.p0.i64(ptr @g, ptr @h, i64 4, i1 true)
  ret i32 0
}
