; ERROR: Unsupported function argument: a <vscale x 8 x i1> would be passed at UNSUPPORTED
; the first mask goes in v0 and the next 16 in v8-v23, which leaves none
; for the 18th
define <vscale x 8 x i1> @test(<vscale x 8 x i1> %m0, <vscale x 8 x i1> %m1, <vscale x 8 x i1> %m2, <vscale x 8 x i1> %m3, <vscale x 8 x i1> %m4, <vscale x 8 x i1> %m5, <vscale x 8 x i1> %m6, <vscale x 8 x i1> %m7, <vscale x 8 x i1> %m8, <vscale x 8 x i1> %m9, <vscale x 8 x i1> %m10, <vscale x 8 x i1> %m11, <vscale x 8 x i1> %m12, <vscale x 8 x i1> %m13, <vscale x 8 x i1> %m14, <vscale x 8 x i1> %m15, <vscale x 8 x i1> %m16, <vscale x 8 x i1> %m17) {
  ret <vscale x 8 x i1> %m17
}
