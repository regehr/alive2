; CHECK: 1 correct

define <2 x double> @f(<2 x double> %a, <2 x double> %b) {
  %e = shufflevector <2 x double> %a, <2 x double> %b, <2 x i32> <i32 0, i32 2>
  %o = shufflevector <2 x double> %a, <2 x double> %b, <2 x i32> <i32 1, i32 3>
  %r = call <2 x double> @llvm.minnum.v2f64(<2 x double> %e, <2 x double> %o)
  ret <2 x double> %r
}
