define i32 @f(half %x) "target-features"="+fullfp16" {
  %r = fptosi half %x to i32
  ret i32 %r
}
