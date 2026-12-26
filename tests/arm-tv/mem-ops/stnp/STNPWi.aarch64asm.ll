define void @f(ptr %p, i32 %a, i32 %b) {
  %p0 = getelementptr i8, ptr %p, i64 -4
  %p1 = getelementptr i8, ptr %p, i64 0
  store i32 %a, ptr %p0, align 1
  store i32 %b, ptr %p1, align 1
  ret void
}
