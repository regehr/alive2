define i1 @f(half %a, half %b) {
  %r = fcmp olt half %a, %b
  ret i1 %r
}
