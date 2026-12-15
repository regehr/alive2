define <4 x i16> @f(<4 x half> %x, <4 x half> %y) "target-features"="+fullfp16" {
  %a = call <4 x half> @llvm.fabs.v4f16(<4 x half> %x)
  %b = call <4 x half> @llvm.fabs.v4f16(<4 x half> %y)
  %c = fcmp oge <4 x half> %a, %b
  %r = sext <4 x i1> %c to <4 x i16>
  ret <4 x i16> %r
}
