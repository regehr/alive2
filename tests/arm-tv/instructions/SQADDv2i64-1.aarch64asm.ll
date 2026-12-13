define <2 x i64> @f(<2 x i64> %a, <2 x i64> %b) {
  %r = call <2 x i64> @llvm.sadd.sat.v2i64(<2 x i64> %a, <2 x i64> %b)
  ret <2 x i64> %r
}
