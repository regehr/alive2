define void @f(ptr %p, <1 x i64> %v, <1 x i64> %w) {
  store <1 x i64> %v, ptr %p, align 1
  %q = getelementptr i8, ptr %p, i64 8
  store <1 x i64> %w, ptr %q, align 1
  ret void
}
