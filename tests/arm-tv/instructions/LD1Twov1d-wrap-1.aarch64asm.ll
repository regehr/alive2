; the register list starts at v31 and wraps around to v0, which gets the
; second doubleword
define <1 x i64> @f(ptr %p) {
  %v = load <2 x i64>, ptr %p, align 1
  %r = shufflevector <2 x i64> %v, <2 x i64> poison, <1 x i32> <i32 1>
  ret <1 x i64> %r
}
