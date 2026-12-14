; vfwadd.wv vd, vs2, vs1 adds the widened vs1 to the already-wide vs2
define <2 x double> @test(<2 x double> %w, <2 x float> %y) {
  %yw = fpext <2 x float> %y to <2 x double>
  %r = fadd <2 x double> %w, %yw
  ret <2 x double> %r
}
