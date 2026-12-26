define void @f(ptr %p, <2 x i32> %a, <2 x i32> %b) {
  %p0 = getelementptr i8, ptr %p, i64 -8
  %p1 = getelementptr i8, ptr %p, i64 0
  store <2 x i32> %a, ptr %p0, align 1
  store <2 x i32> %b, ptr %p1, align 1
  ret void
}
