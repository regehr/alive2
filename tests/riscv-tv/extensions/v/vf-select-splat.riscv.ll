define <vscale x 1 x float> @test(<vscale x 1 x i1> %c, <vscale x 1 x float> %x, float %f) {
  %i = insertelement <vscale x 1 x float> poison, float %f, i64 0
  %sp = shufflevector <vscale x 1 x float> %i, <vscale x 1 x float> poison, <vscale x 1 x i32> zeroinitializer
  %r = select <vscale x 1 x i1> %c, <vscale x 1 x float> %sp, <vscale x 1 x float> %x
  ret <vscale x 1 x float> %r
}
