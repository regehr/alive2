; vfwcvt.rtz.xu.f.v converts to an unsigned integer of twice the width,
; rounding toward zero
define <2 x i64> @test(<2 x float> %x) {
  %r = fptoui <2 x float> %x to <2 x i64>
  ret <2 x i64> %r
}
