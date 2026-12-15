; CHECK: 1 incorrect transformations

; converts the argument as a half instead of a bfloat
define float @f(bfloat %x) "target-features"="+zfbfmin" {
  %r = fpext bfloat %x to float
  ret float %r
}
