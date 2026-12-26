define void @f(ptr %p, ptr %q) {
  %p0 = getelementptr i8, ptr %p, i64 -16
  %p1 = getelementptr i8, ptr %p, i64 0
  %a = load i128, ptr %p0, align 1
  %b = load i128, ptr %p1, align 1
  %q1 = getelementptr i8, ptr %q, i64 16
  store i128 %a, ptr %q, align 1
  store i128 %b, ptr %q1, align 1
  ret void
}
