; the register list starts at v31 and wraps around to v0; ld2
; de-interleaves, so v0 gets elements 1 and 3
define <2 x i64> @f(ptr %p) {
  %v = load <4 x i64>, ptr %p, align 1
  %r = shufflevector <4 x i64> %v, <4 x i64> poison, <2 x i32> <i32 1, i32 3>
  ret <2 x i64> %r
}
