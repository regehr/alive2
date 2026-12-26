define void @f(ptr %p, ptr %q) {
  %p0 = getelementptr i8, ptr %p, i64 -4
  %p1 = getelementptr i8, ptr %p, i64 0
  %a = load i32, ptr %p0, align 1
  %b = load i32, ptr %p1, align 1
  %q1 = getelementptr i8, ptr %q, i64 4
  store i32 %a, ptr %q, align 1
  store i32 %b, ptr %q1, align 1
  ret void
}
