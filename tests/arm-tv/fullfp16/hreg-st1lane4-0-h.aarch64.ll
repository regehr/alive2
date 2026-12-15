define void @f(<4 x half> %v, ptr %p) "target-features"="+fullfp16,+bf16" {
  %x = extractelement <4 x half> %v, i64 0
  store half %x, ptr %p
  ret void
}
