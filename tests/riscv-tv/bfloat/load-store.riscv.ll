define void @f(ptr %p, ptr %q) {
  %v = load bfloat, ptr %p
  store bfloat %v, ptr %q
  ret void
}
