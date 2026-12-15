define ptr @f(ptr %p, bfloat %x) "target-features"="+fullfp16,+bf16" {
  %q = getelementptr bfloat, ptr %p, i64 1
  store bfloat %x, ptr %q
  ret ptr %q
}
