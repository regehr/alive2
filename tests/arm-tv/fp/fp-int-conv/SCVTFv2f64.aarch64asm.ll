; CHECK: 1 correct transformations
; TEST-ARGS: -smt-to=60000
define <2 x double> @f(<2 x i64> %x) {
  %r = sitofp <2 x i64> %x to <2 x double>
  ret <2 x double> %r
}
