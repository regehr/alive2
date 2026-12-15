define <8 x half> @f(<8 x half> %v, ptr %p) "target-features"="+fullfp16,+bf16" {
  %x = load half, ptr %p
  %r = insertelement <8 x half> %v, half %x, i64 3
  ret <8 x half> %r
}
