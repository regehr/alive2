; CHECK: ERROR: vectors of bfloat need Zvfbfmin, which RVA23U64 does not include
define <8 x bfloat> @f(ptr %p) {
  %r = load <8 x bfloat>, ptr %p
  ret <8 x bfloat> %r
}
