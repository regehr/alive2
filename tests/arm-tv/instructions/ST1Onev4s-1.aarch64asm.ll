define void @f(ptr %p, <4 x i32> %v) {
  store <4 x i32> %v, ptr %p, align 1
  ret void
}
