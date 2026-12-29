; https://github.com/AliveToolkit/alive2/issues/1487

declare void @memset_pattern4(ptr, ptr, i64)

define i8 @src() {
  %pat = alloca [4 x i8]
  store <4 x i8> <i8 1, i8 2, i8 3, i8 4>, ptr %pat, align 1
  %dst = alloca [6 x i8]
  %p = getelementptr i8, ptr %dst, i64 1
  call void @memset_pattern4(ptr %p, ptr %pat, i64 5)
  %v = load i8, ptr %p
  ret i8 %v
}

define i8 @tgt() {
  ret i8 2
}

; ERROR: Value mismatch
