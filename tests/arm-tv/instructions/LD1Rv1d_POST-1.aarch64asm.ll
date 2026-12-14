; ld1r of a single 64-bit element, with post-indexing
define <1 x i64> @f(ptr %p) {
  %x = load i64, ptr %p
  %v = insertelement <1 x i64> poison, i64 %x, i64 0
  ret <1 x i64> %v
}
