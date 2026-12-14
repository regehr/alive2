define <4 x float> @f(<2 x float> %lo, <2 x double> %a) {
  %t = fptrunc <2 x double> %a to <2 x float>
  %r = shufflevector <2 x float> %lo, <2 x float> %t, <4 x i32> <i32 0, i32 1, i32 2, i32 3>
  ret <4 x float> %r
}
