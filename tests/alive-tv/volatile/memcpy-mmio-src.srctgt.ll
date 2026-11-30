; Copying from a non-dereferenceable address writes target-specific bytes, so
; dst may change.
@g = global i32 0

define i32 @src() {
  store i32 0, ptr @g
  call void @llvm.memcpy.p0.p0.i64(ptr @g, ptr null, i64 4, i1 true)
  %v = load i32, ptr @g
  ret i32 %v
}

define i32 @tgt() {
  store i32 0, ptr @g
  call void @llvm.memcpy.p0.p0.i64(ptr @g, ptr null, i64 4, i1 true)
  ret i32 0
}

; ERROR: Value mismatch
