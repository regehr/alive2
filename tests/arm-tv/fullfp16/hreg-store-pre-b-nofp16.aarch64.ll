define ptr @f(ptr %p, bfloat %x) {
  %q = getelementptr bfloat, ptr %p, i64 1
  store bfloat %x, ptr %q
  ret ptr %q
}
