define void @f(ptr %p, <8 x half> %a) {
  store <8 x half> %a, ptr %p
  ret void
}
