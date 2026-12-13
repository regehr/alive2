define void @f(ptr %p, <8 x i8> %v, <8 x i8> %w) {
  store <8 x i8> %v, ptr %p, align 1
  %q = getelementptr i8, ptr %p, i64 8
  store <8 x i8> %w, ptr %q, align 1
  ret void
}
