define float @f(bfloat %x) "target-features"="+zfbfmin" {
  %r = fpext bfloat %x to float
  ret float %r
}
