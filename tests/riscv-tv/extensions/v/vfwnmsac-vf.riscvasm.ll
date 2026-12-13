; vfwnmsac.vf vd, rs1, vs2: vd = -(widen(rs1) * widen(vs2)) + vd
;
; Z3 can't decide a double-precision fma in reasonable time, even with a
; constant operand, so this only checks the shape of the lifted code. Drop
; the TEST-ARGS line to verify it properly, given a long timeout.
; TEST-ARGS: -skip-verification
; CHECK: fneg <2 x double>
; CHECK: @llvm.fma.v2f64(
define <2 x double> @test(<2 x float> %y, <2 x double> %z, float %s) {
  %si = insertelement <2 x float> poison, float %s, i64 0
  %ss = shufflevector <2 x float> %si, <2 x float> poison, <2 x i32> zeroinitializer
  %xw = fpext <2 x float> %ss to <2 x double>
  %yw = fpext <2 x float> %y to <2 x double>
  %nx = fneg <2 x double> %xw
  %r = call <2 x double> @llvm.fma.v2f64(<2 x double> %nx, <2 x double> %yw, <2 x double> %z)
  ret <2 x double> %r
}
