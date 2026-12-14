define <4 x half> @f(<4 x half> %a0, <4 x half> %a1, <4 x half> %a2, <4 x half> %a3, <4 x half> %a4, <4 x half> %a5, <4 x half> %a6, <4 x half> %a7, <4 x half> %a8, <8 x half> %a9) {
  %r = shufflevector <8 x half> %a9, <8 x half> poison, <4 x i32> <i32 1, i32 3, i32 5, i32 7>
  %s = fadd <4 x half> %r, %a8
  ret <4 x half> %a8
}
