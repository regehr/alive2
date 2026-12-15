; CHECK: 1 incorrect transformations
; st1 { v0.h }[1] stores lane 1, not lane 3
define void @f(<8 x bfloat> %v, ptr %p) "target-features"="+bf16" {
  %x = extractelement <8 x bfloat> %v, i64 3
  store bfloat %x, ptr %p
  ret void
}
