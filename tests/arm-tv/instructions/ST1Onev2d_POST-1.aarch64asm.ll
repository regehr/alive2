define void @f(ptr %p, <2 x i64> %v, <2 x i64> %w) {
  store <2 x i64> %v, ptr %p, align 1
  %q = getelementptr i8, ptr %p, i64 16
  store <2 x i64> %w, ptr %q, align 1
  ret void
}
