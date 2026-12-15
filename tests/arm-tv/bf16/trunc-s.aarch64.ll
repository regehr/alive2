define bfloat @f(float %x) "target-features"="+bf16" {
  %r = fptrunc float %x to bfloat
  ret bfloat %r
}
