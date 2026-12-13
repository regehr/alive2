define void @f(ptr %p, <16 x i8> %v) {
  store <16 x i8> %v, ptr %p, align 1
  ret void
}
