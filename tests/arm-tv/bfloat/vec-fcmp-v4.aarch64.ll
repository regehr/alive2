define <4 x i32> @f(<4 x bfloat> %a, <4 x bfloat> %b) {
  %c = fcmp olt <4 x bfloat> %a, %b
  %r = sext <4 x i1> %c to <4 x i32>
  ret <4 x i32> %r
}
