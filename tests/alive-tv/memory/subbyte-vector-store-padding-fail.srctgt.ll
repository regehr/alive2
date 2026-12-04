; ERROR: Value mismatch
; lane 2 defined -> padding zero -> lane 3 of a <4 x i4> reload is 0
define <4 x i4> @src(ptr %p) {
  store <3 x i4> <i4 1, i4 poison, i4 2>, ptr %p
  %v = load <4 x i4>, ptr %p
  ret <4 x i4> %v
}
define <4 x i4> @tgt(ptr %p) {
  store <3 x i4> <i4 1, i4 poison, i4 2>, ptr %p
  ret <4 x i4> <i4 1, i4 9, i4 2, i4 1>
}
