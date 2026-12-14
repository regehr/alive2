define <8 x half> @f(half %a) {
  %i = insertelement <8 x half> poison, half %a, i32 0
  %r = shufflevector <8 x half> %i, <8 x half> poison, <8 x i32> zeroinitializer
  ret <8 x half> %r
}
