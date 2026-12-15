; CHECK: 1 incorrect transformations
; truncating the low 16 bits rounds toward zero, not to nearest
define bfloat @f(float %x) "target-features"="+bf16" {
  %r = fptrunc float %x to bfloat
  ret bfloat %r
}
