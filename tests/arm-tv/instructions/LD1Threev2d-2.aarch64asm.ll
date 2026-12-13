; ld1 with 3 registers loads consecutive memory, without the
; de-interleaving of ld3: the last register gets the last 16 bytes
define <2 x i64> @f(ptr %p) {
  %v = load <6 x i64>, ptr %p, align 1
  %r = shufflevector <6 x i64> %v, <6 x i64> poison, <2 x i32> <i32 4, i32 5>
  ret <2 x i64> %r
}
