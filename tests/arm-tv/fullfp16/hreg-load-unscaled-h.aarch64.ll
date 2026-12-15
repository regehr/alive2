define half @f(ptr %p) "target-features"="+fullfp16,+bf16" {
  %q = getelementptr i8, ptr %p, i64 -3
  %r = load half, ptr %q
  ret half %r
}
