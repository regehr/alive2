; a register list starting at v29; ld3 de-interleaves, so v30 gets
; elements 1, 4, 7, 10
define <4 x i32> @f(ptr %p) {
  %v = load <12 x i32>, ptr %p, align 1
  %r = shufflevector <12 x i32> %v, <12 x i32> poison, <4 x i32> <i32 1, i32 4, i32 7, i32 10>
  ret <4 x i32> %r
}
