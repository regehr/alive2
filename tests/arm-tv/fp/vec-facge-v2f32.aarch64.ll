define <2 x i32> @f(<2 x float> %x, <2 x float> %y) {
  %a = call <2 x float> @llvm.fabs.v2f32(<2 x float> %x)
  %b = call <2 x float> @llvm.fabs.v2f32(<2 x float> %y)
  %c = fcmp oge <2 x float> %a, %b
  %r = sext <2 x i1> %c to <2 x i32>
  ret <2 x i32> %r
}
