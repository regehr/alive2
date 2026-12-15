define bfloat @f(<8 x bfloat> %v, i64 %i) "target-features"="+fullfp16,+bf16" {
  %j = and i64 %i, 7
  %r = extractelement <8 x bfloat> %v, i64 %j
  ret bfloat %r
}
