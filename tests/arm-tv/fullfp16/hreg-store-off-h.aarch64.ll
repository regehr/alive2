define void @f(ptr %p, half %x) "target-features"="+fullfp16,+bf16" {
  %q = getelementptr half, ptr %p, i64 9
  store half %x, ptr %q
  ret void
}
