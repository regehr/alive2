; XFAIL: Value mismatch
; BUG: the lifter takes the pairs from Vm before Vn
; pairwise minimum over the concatenation of the two sources
define <4 x i16> @f(<4 x i16> %a, <4 x i16> %b) {
  %e = shufflevector <4 x i16> %a, <4 x i16> %b, <4 x i32> <i32 0, i32 2, i32 4, i32 6>
  %o = shufflevector <4 x i16> %a, <4 x i16> %b, <4 x i32> <i32 1, i32 3, i32 5, i32 7>
  %r = call <4 x i16> @llvm.smin.v4i16(<4 x i16> %e, <4 x i16> %o)
  ret <4 x i16> %r
}
