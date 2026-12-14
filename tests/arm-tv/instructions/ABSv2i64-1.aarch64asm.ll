; abs of the most negative value is itself
define <2 x i64> @f(<2 x i64> %a) {
  %r = call <2 x i64> @llvm.abs.v2i64(<2 x i64> %a, i1 false)
  ret <2 x i64> %r
}
