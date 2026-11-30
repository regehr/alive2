; The target-specific bytes copied from a non-dereferenceable address are the
; same in source and target.
@g = global [8 x i8] zeroinitializer

define i8 @src(i64 %n, i64 %i) {
  call void @llvm.memcpy.p0.p0.i64(ptr @g, ptr null, i64 4, i1 true)
  call void @llvm.memmove.p0.p0.i64(ptr @g, ptr null, i64 %n, i1 true)
  %p = getelementptr i8, ptr @g, i64 %i
  %v = load i8, ptr %p
  ret i8 %v
}

define i8 @tgt(i64 %n, i64 %i) {
  call void @llvm.memcpy.p0.p0.i64(ptr @g, ptr null, i64 4, i1 true)
  call void @llvm.memmove.p0.p0.i64(ptr @g, ptr null, i64 %n, i1 true)
  %p = getelementptr i8, ptr @g, i64 %i
  %v = load i8, ptr %p
  ret i8 %v
}
