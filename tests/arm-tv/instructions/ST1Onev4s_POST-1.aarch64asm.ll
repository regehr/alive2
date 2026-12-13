define void @f(ptr %p, <4 x i32> %v, <4 x i32> %w) {
  store <4 x i32> %v, ptr %p, align 1
  %q = getelementptr i8, ptr %p, i64 16
  store <4 x i32> %w, ptr %q, align 1
  ret void
}
