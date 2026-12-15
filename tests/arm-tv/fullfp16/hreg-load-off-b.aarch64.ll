define bfloat @f(ptr %p) "target-features"="+fullfp16,+bf16" {
  %q = getelementptr bfloat, ptr %p, i64 7
  %r = load bfloat, ptr %q
  ret bfloat %r
}
