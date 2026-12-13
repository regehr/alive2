; Like a volatile load, reading the source of a volatile memcpy may modify it.
@g = global i32 0
@h = global i32 0

define i32 @src() {
  store i32 1, ptr @h
  call void @llvm.memcpy.p0.p0.i64(ptr @g, ptr @h, i64 4, i1 true)
  %v = load i32, ptr @h
  ret i32 %v
}

define i32 @tgt() {
  store i32 1, ptr @h
  call void @llvm.memcpy.p0.p0.i64(ptr @g, ptr @h, i64 4, i1 true)
  ret i32 1
}

; ERROR: Value mismatch
