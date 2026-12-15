define <4 x half> @f(<4 x half> %a, half %s) "target-features"="+zvfh" {
  %i = insertelement <4 x half> poison, half %s, i64 0
  %b = shufflevector <4 x half> %i, <4 x half> poison, <4 x i32> zeroinitializer
  %r = fadd <4 x half> %a, %b
  ret <4 x half> %r
}
