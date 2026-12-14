define void @f(ptr %p, bfloat %a) {
  store bfloat %a, ptr %p
  ret void
}
