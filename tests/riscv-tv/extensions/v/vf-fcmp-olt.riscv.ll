define <vscale x 2 x i1> @test(<vscale x 2 x float> %x, <vscale x 2 x float> %y) {
  %r = fcmp olt <vscale x 2 x float> %x, %y
  ret <vscale x 2 x i1> %r
}
