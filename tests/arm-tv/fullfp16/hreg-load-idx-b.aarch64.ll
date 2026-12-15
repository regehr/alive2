define bfloat @f(ptr %p, i64 %i) "target-features"="+fullfp16,+bf16" {
  %q = getelementptr bfloat, ptr %p, i64 %i
  %r = load bfloat, ptr %q
  ret bfloat %r
}
