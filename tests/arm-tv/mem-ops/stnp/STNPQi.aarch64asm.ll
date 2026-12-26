define void @f(ptr %p, <4 x i32> %a, <4 x i32> %b) {
  %p0 = getelementptr i8, ptr %p, i64 -16
  %p1 = getelementptr i8, ptr %p, i64 0
  store <4 x i32> %a, ptr %p0, align 1
  store <4 x i32> %b, ptr %p1, align 1
  ret void
}
