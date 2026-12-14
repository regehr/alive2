; ERROR: Unsupported function argument: a <16 x i1> would be passed at UNSUPPORTED
; the first mask goes in v0 and the next 16 in v8-v23, which leaves none
; for the 18th
define <16 x i1> @test(<16 x i1> %m0, <16 x i1> %m1, <16 x i1> %m2, <16 x i1> %m3, <16 x i1> %m4, <16 x i1> %m5, <16 x i1> %m6, <16 x i1> %m7, <16 x i1> %m8, <16 x i1> %m9, <16 x i1> %m10, <16 x i1> %m11, <16 x i1> %m12, <16 x i1> %m13, <16 x i1> %m14, <16 x i1> %m15, <16 x i1> %m16, <16 x i1> %m17) {
  ret <16 x i1> %m17
}
