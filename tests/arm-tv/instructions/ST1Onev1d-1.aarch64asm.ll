define void @f(ptr %p, <1 x i64> %v) {
  store <1 x i64> %v, ptr %p, align 1
  ret void
}
