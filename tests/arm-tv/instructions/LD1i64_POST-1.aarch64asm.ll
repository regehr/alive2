; ld1 to one lane, with post-indexing by a register
define <2 x i64> @f(<2 x i64> %v, ptr %p, i64 %n) {
  %x = load i64, ptr %p
  %r = insertelement <2 x i64> %v, i64 %x, i64 1
  ret <2 x i64> %r
}
