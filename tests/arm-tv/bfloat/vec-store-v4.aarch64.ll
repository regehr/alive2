define void @f(ptr %p, <4 x bfloat> %a) {
  store <4 x bfloat> %a, ptr %p
  ret void
}
