; CHECK: 1 correct transformations
define <2 x i64> @f(<2 x double> %x) {
  %i = call <2 x i64> @llvm.fptoui.sat.v2i64.v2f64(<2 x double> %x)
  ret <2 x i64> %i
}
declare <2 x i64> @llvm.fptoui.sat.v2i64.v2f64(<2 x double>)
