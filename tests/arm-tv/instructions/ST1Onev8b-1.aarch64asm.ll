define void @f(ptr %p, <8 x i8> %v) {
  store <8 x i8> %v, ptr %p, align 1
  ret void
}
