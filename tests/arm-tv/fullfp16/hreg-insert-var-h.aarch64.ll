define <8 x half> @f(<8 x half> %v, half %x, i64 %i) "target-features"="+fullfp16,+bf16" {
  %j = and i64 %i, 7
  %r = insertelement <8 x half> %v, half %x, i64 %j
  ret <8 x half> %r
}
