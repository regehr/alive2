define void @f(<8 x bfloat> %v, ptr %p) "target-features"="+fullfp16,+bf16" {
  %x = extractelement <8 x bfloat> %v, i64 3
  store bfloat %x, ptr %p
  ret void
}
