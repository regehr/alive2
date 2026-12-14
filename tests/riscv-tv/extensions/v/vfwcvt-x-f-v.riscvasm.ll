; vfwcvt.x.f.v converts to a signed integer of twice the width, rounding
; to nearest, ties to even
define <2 x i64> @test(<2 x float> %x) {
  %t = call <2 x float> @llvm.roundeven.v2f32(<2 x float> %x)
  %r = fptosi <2 x float> %t to <2 x i64>
  ret <2 x i64> %r
}
