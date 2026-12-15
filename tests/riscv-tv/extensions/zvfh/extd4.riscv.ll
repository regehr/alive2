define <4 x double> @f(<4 x half> %a) "target-features"="+zvfh" {
  %r = fpext <4 x half> %a to <4 x double>
  ret <4 x double> %r
}
