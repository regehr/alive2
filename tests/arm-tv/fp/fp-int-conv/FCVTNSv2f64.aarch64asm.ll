; CHECK: 1 correct transformations
define <2 x i64> @f(<2 x double> %x) {
  %r = call <2 x double> @llvm.roundeven.v2f64(<2 x double> %x)
  %i = call <2 x i64> @llvm.fptosi.sat.v2i64.v2f64(<2 x double> %r)
  ret <2 x i64> %i
}
declare <2 x double> @llvm.roundeven.v2f64(<2 x double>)
declare <2 x i64> @llvm.fptosi.sat.v2i64.v2f64(<2 x double>)
