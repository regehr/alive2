define <4 x half> @f(<4 x half> %x, half %s) "target-features"="+fullfp16" {
  %i = insertelement <4 x half> poison, half %s, i64 0
  %y = shufflevector <4 x half> %i, <4 x half> poison, <4 x i32> zeroinitializer
  %r = fmul <4 x half> %x, %y
  ret <4 x half> %r
}
