define <8 x bfloat> @f(<8 x bfloat> %v, <8 x bfloat> %w) "target-features"="+fullfp16,+bf16" {
  %x = extractelement <8 x bfloat> %w, i64 1
  %r = insertelement <8 x bfloat> %v, bfloat %x, i64 2
  ret <8 x bfloat> %r
}
