; ld1 with 4 registers loads consecutive memory, without the
; de-interleaving of ld4: the last register gets the last 16 bytes
define <2 x i64> @f(ptr %p) {
  %v = load <8 x i64>, ptr %p, align 1
  %r = shufflevector <8 x i64> %v, <8 x i64> poison, <2 x i32> <i32 6, i32 7>
  ret <2 x i64> %r
}
