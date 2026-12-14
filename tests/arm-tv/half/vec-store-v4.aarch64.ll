define void @f(ptr %p, <4 x half> %a) {
  store <4 x half> %a, ptr %p
  ret void
}
