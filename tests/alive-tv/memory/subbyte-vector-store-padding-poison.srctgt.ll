; lane 2 poison -> padding poison -> lane 3 poison
define <4 x i4> @src(ptr %p) {
  store <3 x i4> <i4 1, i4 3, i4 poison>, ptr %p
  %v = load <4 x i4>, ptr %p
  ret <4 x i4> %v
}
define <4 x i4> @tgt(ptr %p) {
  store <3 x i4> <i4 1, i4 3, i4 poison>, ptr %p
  ret <4 x i4> <i4 1, i4 3, i4 7, i4 7>
}
