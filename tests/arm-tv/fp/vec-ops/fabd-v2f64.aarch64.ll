define <2 x double> @f(<2 x double> %x, <2 x double> %y) {
  %a = fsub <2 x double> %x, %y
  %r = call <2 x double> @llvm.fabs.v2f64(<2 x double> %a)
  ret <2 x double> %r
}
