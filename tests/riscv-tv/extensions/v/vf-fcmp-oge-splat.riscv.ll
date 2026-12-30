define <vscale x 2 x i1> @test(<vscale x 2 x float> %x, float %s) {
  %h = insertelement <vscale x 2 x float> poison, float %s, i64 0
  %sp = shufflevector <vscale x 2 x float> %h, <vscale x 2 x float> poison, <vscale x 2 x i32> zeroinitializer
  %r = fcmp oge <vscale x 2 x float> %x, %sp
  ret <vscale x 2 x i1> %r
}
