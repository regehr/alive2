define double @f(<2 x double> %x) "target-features"="+fullfp16" {
  %a = extractelement <2 x double> %x, i64 0
  %b = extractelement <2 x double> %x, i64 1
  %r = fadd double %a, %b
  ret double %r
}
