define void @f(ptr %p, <8 x i16> %v, <8 x i16> %w) {
  store <8 x i16> %v, ptr %p, align 1
  %q = getelementptr i8, ptr %p, i64 16
  store <8 x i16> %w, ptr %q, align 1
  ret void
}
