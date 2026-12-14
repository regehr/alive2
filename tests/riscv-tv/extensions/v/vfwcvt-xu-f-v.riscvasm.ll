; vfwcvt.xu.f.v converts to an unsigned integer of twice the width,
; rounding to nearest, ties to even
define <2 x i64> @test(<2 x float> %x) {
  %t = call <2 x float> @llvm.roundeven.v2f32(<2 x float> %x)
  %r = fptoui <2 x float> %t to <2 x i64>
  ret <2 x i64> %r
}
