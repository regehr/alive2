define <2 x double> @f(<2 x float> %a) {
  %r = fpext <2 x float> %a to <2 x double>
  ret <2 x double> %r
}
