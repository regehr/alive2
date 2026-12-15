define <2 x i64> @f(<2 x double> %x, <2 x double> %y) {
  %a = call <2 x double> @llvm.fabs.v2f64(<2 x double> %x)
  %b = call <2 x double> @llvm.fabs.v2f64(<2 x double> %y)
  %c = fcmp ogt <2 x double> %a, %b
  %r = sext <2 x i1> %c to <2 x i64>
  ret <2 x i64> %r
}
