define i32 @f(bfloat %x) "target-features"="+zfbfmin" {
  %r = fptosi bfloat %x to i32
  ret i32 %r
}
