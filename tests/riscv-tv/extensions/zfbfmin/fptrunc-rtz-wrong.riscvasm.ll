; CHECK: 1 incorrect transformations

; rounds toward zero instead of to nearest, even
define bfloat @f(float %x) "target-features"="+zfbfmin" {
  %r = fptrunc float %x to bfloat
  ret bfloat %r
}
