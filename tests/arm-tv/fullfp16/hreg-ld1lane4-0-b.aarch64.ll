define <4 x bfloat> @f(<4 x bfloat> %v, ptr %p) "target-features"="+fullfp16,+bf16" {
  %x = load bfloat, ptr %p
  %r = insertelement <4 x bfloat> %v, bfloat %x, i64 0
  ret <4 x bfloat> %r
}
