; without Zvfbfmin, llc splits this into scalars and returns it through memory
; CHECK: ERROR: vectors of bfloat need Zvfbfmin, which RVA23U64 does not include
define <4 x bfloat> @f(<4 x bfloat> %a, <4 x bfloat> %b) {
  ret <4 x bfloat> %b
}
