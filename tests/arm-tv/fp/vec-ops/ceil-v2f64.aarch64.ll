define <2 x double> @f(<2 x double> %x) {
  %r = call <2 x double> @llvm.ceil.v2f64(<2 x double> %x)
  ret <2 x double> %r
}
