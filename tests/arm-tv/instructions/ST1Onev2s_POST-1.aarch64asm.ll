define void @f(ptr %p, <2 x i32> %v, <2 x i32> %w) {
  store <2 x i32> %v, ptr %p, align 1
  %q = getelementptr i8, ptr %p, i64 8
  store <2 x i32> %w, ptr %q, align 1
  ret void
}
