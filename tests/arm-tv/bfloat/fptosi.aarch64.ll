define i32 @f(bfloat %a) {
  %r = fptosi bfloat %a to i32
  ret i32 %r
}
