define half @f(ptr %p) "target-features"="+fullfp16,+bf16" {
  %r = load half, ptr %p
  ret half %r
}
