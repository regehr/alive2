define <vscale x 1 x i1> @test(<vscale x 1 x double> %x, <vscale x 1 x double> %y) {
  %r = fcmp oeq <vscale x 1 x double> %x, %y
  ret <vscale x 1 x i1> %r
}
