define bfloat @f(i32 %x) "target-features"="+bf16" {
  %r = sitofp i32 %x to bfloat
  ret bfloat %r
}
