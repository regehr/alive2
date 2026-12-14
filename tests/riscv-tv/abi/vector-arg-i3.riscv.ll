; ERROR: Unsupported function argument: a <4 x i3> would be passed at UNSUPPORTED
define <4 x i3> @test(<4 x i3> %a) {
  ret <4 x i3> %a
}
