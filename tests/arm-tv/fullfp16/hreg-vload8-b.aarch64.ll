define <8 x bfloat> @f(ptr %p) "target-features"="+fullfp16,+bf16" {
  %r = load <8 x bfloat>, ptr %p
  ret <8 x bfloat> %r
}
