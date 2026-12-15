define i1 @f(half %x, half %y, half %z) "target-features"="+fullfp16" {
  %c = fcmp olt half %x, %y
  %d = fcmp ogt half %y, %z
  %r = and i1 %c, %d
  ret i1 %r
}
