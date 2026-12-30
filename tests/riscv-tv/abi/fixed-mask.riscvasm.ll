; ERROR: fixed-length vectors of i1 are not supported in parameters and return values
; the psABI says how to pass scalable masks, but not fixed-length ones
define <4 x i1> @test(<4 x i1> %a, <4 x i1> %b) {
  %r = and <4 x i1> %a, %b
  ret <4 x i1> %r
}
