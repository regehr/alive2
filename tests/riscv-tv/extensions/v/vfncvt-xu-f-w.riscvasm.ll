; vfncvt.xu.f.w converts a double to an unsigned integer of half the
; width, rounding to nearest, ties to even
define <2 x i32> @test(<2 x double> %x) {
  %t = call <2 x double> @llvm.roundeven.v2f64(<2 x double> %x)
  %r = fptoui <2 x double> %t to <2 x i32>
  ret <2 x i32> %r
}
