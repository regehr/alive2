define void @f(ptr %p, i64 %a, i64 %b) {
  %p0 = getelementptr i8, ptr %p, i64 -8
  %p1 = getelementptr i8, ptr %p, i64 0
  store i64 %a, ptr %p0, align 1
  store i64 %b, ptr %p1, align 1
  ret void
}
