define i16 @f(half %x) "target-features"="+fullfp16,+bf16" {
  %r = bitcast half %x to i16
  ret i16 %r
}
