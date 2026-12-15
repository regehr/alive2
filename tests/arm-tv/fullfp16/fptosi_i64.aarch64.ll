define i64 @f(half %x) "target-features"="+fullfp16" {
  %r = fptosi half %x to i64
  ret i64 %r
}
