define <2 x float> @f(<2 x double> %a) {
  %r = fptrunc <2 x double> %a to <2 x float>
  ret <2 x float> %r
}
