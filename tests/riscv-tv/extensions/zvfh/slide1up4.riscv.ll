define <4 x half> @f(<4 x half> %a, half %s) "target-features"="+zvfh" {
  %i = insertelement <4 x half> poison, half %s, i64 0
  %r = shufflevector <4 x half> %i, <4 x half> %a, <4 x i32> <i32 0, i32 4, i32 5, i32 6>
  ret <4 x half> %r
}
