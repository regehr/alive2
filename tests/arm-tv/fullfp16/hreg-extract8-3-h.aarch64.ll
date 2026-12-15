define half @f(<8 x half> %v) "target-features"="+fullfp16,+bf16" {
  %r = extractelement <8 x half> %v, i64 3
  ret half %r
}
