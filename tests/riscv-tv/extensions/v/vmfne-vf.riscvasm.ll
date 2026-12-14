; vmfne.vf compares each element of vs2 with the scalar: not equal (true for NaN)
define <2 x i1> @test(<2 x float> %x, float %f) {
  %fi = insertelement <2 x float> poison, float %f, i64 0
  %fs = shufflevector <2 x float> %fi, <2 x float> poison, <2 x i32> zeroinitializer
  %r = fcmp une <2 x float> %x, %fs
  ret <2 x i1> %r
}
