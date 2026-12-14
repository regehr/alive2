define void @f(ptr %p, <8 x bfloat> %a) {
  store <8 x bfloat> %a, ptr %p
  ret void
}
