define i1 @f(bfloat %x, bfloat %y) "target-features"="+zfbfmin" {
  %r = fcmp olt bfloat %x, %y
  ret i1 %r
}
