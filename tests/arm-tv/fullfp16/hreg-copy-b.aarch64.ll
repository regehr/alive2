define void @f(ptr %p, ptr %q) "target-features"="+fullfp16,+bf16" {
  %a = load bfloat, ptr %p
  store bfloat %a, ptr %q
  ret void
}
