; XFAIL: Value mismatch
; BUG: the lifter takes the pairs from Vm before Vn
; pairwise minimum over the concatenation of the two sources
define <8 x i8> @f(<8 x i8> %a, <8 x i8> %b) {
  %e = shufflevector <8 x i8> %a, <8 x i8> %b, <8 x i32> <i32 0, i32 2, i32 4, i32 6, i32 8, i32 10, i32 12, i32 14>
  %o = shufflevector <8 x i8> %a, <8 x i8> %b, <8 x i32> <i32 1, i32 3, i32 5, i32 7, i32 9, i32 11, i32 13, i32 15>
  %r = call <8 x i8> @llvm.smin.v8i8(<8 x i8> %e, <8 x i8> %o)
  ret <8 x i8> %r
}
