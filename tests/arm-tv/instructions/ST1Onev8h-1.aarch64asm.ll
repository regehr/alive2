define void @f(ptr %p, <8 x i16> %v) {
  store <8 x i16> %v, ptr %p, align 1
  ret void
}
