define <4 x bfloat> @f(<4 x bfloat> %a0, <4 x bfloat> %a1, <4 x bfloat> %a2, <4 x bfloat> %a3, <4 x bfloat> %a4, <4 x bfloat> %a5, <4 x bfloat> %a6, <4 x bfloat> %a7, <4 x bfloat> %a8, <8 x bfloat> %a9) {
  %r = shufflevector <8 x bfloat> %a9, <8 x bfloat> poison, <4 x i32> <i32 1, i32 3, i32 5, i32 7>
  %s = fadd <4 x bfloat> %r, %a8
  ret <4 x bfloat> %a8
}
