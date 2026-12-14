define void @f(ptr %p, half %a) {
  store half %a, ptr %p
  ret void
}
