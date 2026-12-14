; RVA23U64 has no vector bfloat (Zvfbfmin)
; CHECK: ERROR: vectors of bfloat need Zvfbfmin, which RVA23U64 does not include
define <vscale x 4 x bfloat> @test(<vscale x 4 x bfloat> %a) {
  ret <vscale x 4 x bfloat> %a
}
