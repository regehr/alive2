define void @f(ptr %p, i64 %i, half %x) "target-features"="+fullfp16,+bf16" {
  %q = getelementptr half, ptr %p, i64 %i
  store half %x, ptr %q
  ret void
}
