define bfloat @f(ptr %p) {
  %r = load bfloat, ptr %p
  ret bfloat %r
}
