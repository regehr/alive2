declare void @g(bfloat %a0, bfloat %a1, bfloat %a2, bfloat %a3, bfloat %a4, bfloat %a5, bfloat %a6, bfloat %a7, bfloat %a8, bfloat %a9)
define void @f(bfloat %x) "target-features"="+fullfp16,+bf16" {
  call void @g(bfloat %x, bfloat %x, bfloat %x, bfloat %x, bfloat %x, bfloat %x, bfloat %x, bfloat %x, bfloat %x, bfloat %x)
  ret void
}
