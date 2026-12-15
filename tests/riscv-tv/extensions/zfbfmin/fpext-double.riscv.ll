define double @f(bfloat %x) "target-features"="+zfbfmin" {
  %r = fpext bfloat %x to double
  ret double %r
}
