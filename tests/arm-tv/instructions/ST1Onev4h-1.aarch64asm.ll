define void @f(ptr %p, <4 x i16> %v) {
  store <4 x i16> %v, ptr %p, align 1
  ret void
}
