; memset_pattern doesn't require aligned pointers

declare void @memset_pattern16(ptr, ptr, i64)

define i32 @src() {
  %pat = alloca [4 x i32], align 16
  store <4 x i32> <i32 1, i32 1, i32 1, i32 1>, ptr %pat, align 16
  %dst = alloca [8 x i32], align 16
  store <8 x i32> zeroinitializer, ptr %dst, align 16
  %p = getelementptr i8, ptr %dst, i64 1
  call void @memset_pattern16(ptr %p, ptr %pat, i64 16)
  %v = load i32, ptr %dst, align 4
  ret i32 %v
}

define i32 @tgt() {
  ret i32 256
}
