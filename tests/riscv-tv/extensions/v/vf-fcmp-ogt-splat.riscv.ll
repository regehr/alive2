define <vscale x 1 x i1> @test(<vscale x 1 x float> %x, float %s) {
  %i = insertelement <vscale x 1 x float> poison, float %s, i64 0
  %sp = shufflevector <vscale x 1 x float> %i, <vscale x 1 x float> poison, <vscale x 1 x i32> zeroinitializer
  %c = fcmp ogt <vscale x 1 x float> %x, %sp
  ret <vscale x 1 x i1> %c
}
