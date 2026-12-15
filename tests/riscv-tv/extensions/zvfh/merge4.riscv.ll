define <4 x half> @f(<4 x i1> %m, <4 x half> %a, half %s) "target-features"="+zvfh" {
  %i = insertelement <4 x half> poison, half %s, i64 0
  %b = shufflevector <4 x half> %i, <4 x half> poison, <4 x i32> zeroinitializer
  %r = select <4 x i1> %m, <4 x half> %b, <4 x half> %a
  ret <4 x half> %r
}
