; CHECK: 1 correct transformations
define <2 x i64> @f(<2 x double> %x) {
  %m = fmul <2 x double> %x, splat (double 0x43C0000000000000)
  %i = call <2 x i64> @llvm.fptoui.sat.v2i64.v2f64(<2 x double> %m)
  ret <2 x i64> %i
}
declare <2 x i64> @llvm.fptoui.sat.v2i64.v2f64(<2 x double>)
