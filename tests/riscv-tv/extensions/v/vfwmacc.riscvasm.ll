; vfwmacc.vv vd, vs1, vs2: vd = +(widen(vs1) * widen(vs2)) + vd
;
; Z3 can't decide a double-precision fma in reasonable time, even with a
; constant operand, so this only checks the shape of the lifted code. Drop
; the TEST-ARGS line to verify it properly, given a long timeout.
; TEST-ARGS: -skip-verification
; CHECK: fpext <2 x float>
; CHECK: @llvm.fma.v2f64(
; CHECK-NOT: fneg <2 x double>
define <2 x double> @test(<2 x float> %x, <2 x float> %y, <2 x double> %z) {
  %xw = fpext <2 x float> %x to <2 x double>
  %yw = fpext <2 x float> %y to <2 x double>
  %r = call <2 x double> @llvm.fma.v2f64(<2 x double> %xw, <2 x double> %yw, <2 x double> %z)
  ret <2 x double> %r
}
