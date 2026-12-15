define half @f(half %x, half %y, half %a, half %b) "target-features"="+fullfp16" {
  %c = fcmp ogt half %x, %y
  %r = select i1 %c, half %a, half %b
  ret half %r
}
