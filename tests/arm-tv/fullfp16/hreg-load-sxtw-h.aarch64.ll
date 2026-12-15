define half @f(ptr %p, i32 %i) "target-features"="+fullfp16,+bf16" {
  %q = getelementptr half, ptr %p, i32 %i
  %r = load half, ptr %q
  ret half %r
}
