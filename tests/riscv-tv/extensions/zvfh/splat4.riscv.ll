define <4 x half> @f(half %s) "target-features"="+zvfh" {
  %i = insertelement <4 x half> poison, half %s, i64 0
  %r = shufflevector <4 x half> %i, <4 x half> poison, <4 x i32> zeroinitializer
  ret <4 x half> %r
}
