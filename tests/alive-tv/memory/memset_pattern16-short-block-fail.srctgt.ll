; Only the first 5 bytes of the pattern have to be dereferenceable

declare void @memset_pattern16(ptr, ptr, i64)

define i8 @src() {
  %pat = alloca [5 x i8]
  store <5 x i8> <i8 1, i8 2, i8 3, i8 4, i8 5>, ptr %pat, align 1
  %dst = alloca [5 x i8]
  call void @memset_pattern16(ptr %dst, ptr %pat, i64 5)
  %p = getelementptr i8, ptr %dst, i64 4
  %v = load i8, ptr %p
  ret i8 %v
}

define i8 @tgt() {
  ret i8 4
}

; ERROR: Value mismatch
