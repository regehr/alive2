define <2 x float> @f(<2 x float> %x, <2 x float> %y) {
  %a = fsub <2 x float> %x, %y
  %r = call <2 x float> @llvm.fabs.v2f32(<2 x float> %a)
  ret <2 x float> %r
}
