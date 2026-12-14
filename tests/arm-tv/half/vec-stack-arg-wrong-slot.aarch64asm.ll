; CHECK: 1 incorrect transformations

; the ninth vector argument is at [sp], but this loads from [sp, #8]

define <4 x half> @f(<4 x half> %a0, <4 x half> %a1, <4 x half> %a2, <4 x half> %a3, <4 x half> %a4, <4 x half> %a5, <4 x half> %a6, <4 x half> %a7, <4 x half> %a8, <4 x half> %a9) {
  ret <4 x half> %a8
}
