define <1 x i64> @f(<1 x i64> %a) {
  %r = call <1 x i64> @llvm.abs.v1i64(<1 x i64> %a, i1 false)
  ret <1 x i64> %r
}
