; CHECK: 1 correct transformations
; TEST-ARGS: -smt-to=60000
define <2 x double> @f(<2 x i64> %x) {
  %c = sitofp <2 x i64> %x to <2 x double>
  %r = fmul <2 x double> %c, splat (double 0x3DF0000000000000)
  ret <2 x double> %r
}
