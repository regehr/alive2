; A volatile memset to regular, writable memory writes the value.
@g = global i32 1

define i32 @src() {
  call void @llvm.memset.p0.i64(ptr @g, i8 0, i64 4, i1 true)
  %v = load i32, ptr @g
  ret i32 %v
}

define i32 @tgt() {
  call void @llvm.memset.p0.i64(ptr @g, i8 0, i64 4, i1 true)
  ret i32 0
}
