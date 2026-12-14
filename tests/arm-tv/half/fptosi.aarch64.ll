define i32 @f(half %a) {
  %r = fptosi half %a to i32
  ret i32 %r
}
