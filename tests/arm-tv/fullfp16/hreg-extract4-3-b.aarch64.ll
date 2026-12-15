define bfloat @f(<4 x bfloat> %v) "target-features"="+fullfp16,+bf16" {
  %r = extractelement <4 x bfloat> %v, i64 3
  ret bfloat %r
}
