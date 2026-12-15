define float @f(bfloat %x) "target-features"="+bf16" {
  %r = fpext bfloat %x to float
  ret float %r
}
