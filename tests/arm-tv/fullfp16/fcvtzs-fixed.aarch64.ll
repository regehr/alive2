define i32 @f(half %x) "target-features"="+fullfp16" {
  %a = fmul half %x, 0xH4C00
  %r = fptosi half %a to i32
  ret i32 %r
}
