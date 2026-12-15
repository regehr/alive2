define <4 x half> @f(<4 x half> %v, half %x) "target-features"="+fullfp16,+bf16" {
  %r = insertelement <4 x half> %v, half %x, i64 3
  ret <4 x half> %r
}
