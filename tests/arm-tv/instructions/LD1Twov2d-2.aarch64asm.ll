; ld1 with 2 registers loads consecutive memory, without the
; de-interleaving of ld2: the last register gets the last 16 bytes
define <2 x i64> @f(ptr %p) {
  %v = load <4 x i64>, ptr %p, align 1
  %r = shufflevector <4 x i64> %v, <4 x i64> poison, <2 x i32> <i32 2, i32 3>
  ret <2 x i64> %r
}
