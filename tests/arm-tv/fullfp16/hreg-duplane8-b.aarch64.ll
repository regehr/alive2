define <8 x bfloat> @f(<8 x bfloat> %v) "target-features"="+fullfp16,+bf16" {
  %r = shufflevector <8 x bfloat> %v, <8 x bfloat> poison, <8 x i32> <i32 2, i32 2, i32 2, i32 2, i32 2, i32 2, i32 2, i32 2>
  ret <8 x bfloat> %r
}
