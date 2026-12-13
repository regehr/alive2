define void @f(ptr %p, <16 x i8> %v, <16 x i8> %w) {
  store <16 x i8> %v, ptr %p, align 1
  %q = getelementptr i8, ptr %p, i64 16
  store <16 x i8> %w, ptr %q, align 1
  ret void
}
