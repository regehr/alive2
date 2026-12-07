define <2 x double> @f(<2 x double> %0, <2 x double> %1) {
  %3 = call <2 x double> @llvm.minimum.v2f64(<2 x double> %0, <2 x double> %1)
  ret <2 x double> %3
}
