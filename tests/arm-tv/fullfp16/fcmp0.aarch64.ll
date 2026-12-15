define i1 @f(half %x) "target-features"="+fullfp16" {
  %r = fcmp oeq half %x, 0.0
  ret i1 %r
}
