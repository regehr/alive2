define bfloat @f(float %x) "target-features"="+zfbfmin" {
  %r = fptrunc float %x to bfloat
  ret bfloat %r
}
