define bfloat @f(i16 %x) "target-features"="+fullfp16,+bf16" {
  %r = bitcast i16 %x to bfloat
  ret bfloat %r
}
