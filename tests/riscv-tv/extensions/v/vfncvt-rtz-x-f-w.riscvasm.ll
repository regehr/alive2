; vfncvt.rtz.x.f.w converts a double to a signed integer of half the
; width, rounding toward zero
define <2 x i32> @test(<2 x double> %x) {
  %r = fptosi <2 x double> %x to <2 x i32>
  ret <2 x i32> %r
}
