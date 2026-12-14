; ld2 with post-indexing by a register
define <8 x i8> @f(ptr %p, i64 %n) {
  %x = load <16 x i8>, ptr %p
  %e = shufflevector <16 x i8> %x, <16 x i8> poison, <8 x i32> <i32 0, i32 2, i32 4, i32 6, i32 8, i32 10, i32 12, i32 14>
  %o = shufflevector <16 x i8> %x, <16 x i8> poison, <8 x i32> <i32 1, i32 3, i32 5, i32 7, i32 9, i32 11, i32 13, i32 15>
  %r = sub <8 x i8> %e, %o
  ret <8 x i8> %r
}
