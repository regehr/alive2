; ld1 to one lane, with post-indexing by an immediate
define <16 x i8> @f(<16 x i8> %v, ptr %p) {
  %x = load i8, ptr %p
  %r = insertelement <16 x i8> %v, i8 %x, i64 3
  ret <16 x i8> %r
}
