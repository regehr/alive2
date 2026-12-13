define void @f(ptr %p, <4 x i16> %v, <4 x i16> %w) {
  store <4 x i16> %v, ptr %p, align 1
  %q = getelementptr i8, ptr %p, i64 8
  store <4 x i16> %w, ptr %q, align 1
  ret void
}
