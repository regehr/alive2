define <8 x bfloat> @f(bfloat %a) {
  %i = insertelement <8 x bfloat> poison, bfloat %a, i32 0
  %r = shufflevector <8 x bfloat> %i, <8 x bfloat> poison, <8 x i32> zeroinitializer
  ret <8 x bfloat> %r
}
