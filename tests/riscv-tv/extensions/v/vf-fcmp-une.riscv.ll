define <vscale x 1 x i1> @test(<vscale x 1 x float> %x, <vscale x 1 x float> %y) {
  %c = fcmp une <vscale x 1 x float> %x, %y
  ret <vscale x 1 x i1> %c
}
