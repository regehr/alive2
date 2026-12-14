; vfncvt.f.xu.w converts an unsigned integer to a float of half the width,
; rounding to nearest, ties to even
define <2 x float> @test(<2 x i64> %x) {
  %r = uitofp <2 x i64> %x to <2 x float>
  ret <2 x float> %r
}
