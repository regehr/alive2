; vfwcvt.f.x.v converts a signed integer to a float of twice the width,
; which is exact
define <2 x double> @test(<2 x i32> %x) {
  %r = sitofp <2 x i32> %x to <2 x double>
  ret <2 x double> %r
}
