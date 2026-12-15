define <8 x half> @f(ptr %p) "target-features"="+fullfp16,+bf16" {
  %x = load half, ptr %p
  %i = insertelement <8 x half> poison, half %x, i64 0
  %r = shufflevector <8 x half> %i, <8 x half> poison, <8 x i32> zeroinitializer
  ret <8 x half> %r
}
