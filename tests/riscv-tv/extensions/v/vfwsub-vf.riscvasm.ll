; vfwsub.vf widens vs2 and the scalar and subtracts the scalar
define <2 x double> @test(<2 x float> %x, float %f) {
  %fi = insertelement <2 x float> poison, float %f, i64 0
  %fs = shufflevector <2 x float> %fi, <2 x float> poison, <2 x i32> zeroinitializer
  %fw = fpext <2 x float> %fs to <2 x double>
  %xw = fpext <2 x float> %x to <2 x double>
  %r = fsub <2 x double> %xw, %fw
  ret <2 x double> %r
}
