define void @f(ptr %p, <4 x half> %v) "target-features"="+fullfp16,+bf16" {
  store <4 x half> %v, ptr %p
  ret void
}
