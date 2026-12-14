; vfwsub.vv vd, vs2, vs1 widens both operands and computes vs2 - vs1
define <1 x double> @test(<1 x float> %x, <1 x float> %y) {
  %xw = fpext <1 x float> %x to <1 x double>
  %yw = fpext <1 x float> %y to <1 x double>
  %r = fsub <1 x double> %xw, %yw
  ret <1 x double> %r
}
