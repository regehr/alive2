define double @f(<2 x double> %v) {
  %r = call double @llvm.vector.reduce.fmaximum.v2f64(<2 x double> %v)
  ret double %r
}
