define <8 x i16> @f(<8 x half> %x, <8 x half> %y) "target-features"="+fullfp16" {
  %a = call <8 x half> @llvm.fabs.v8f16(<8 x half> %x)
  %b = call <8 x half> @llvm.fabs.v8f16(<8 x half> %y)
  %c = fcmp ogt <8 x half> %a, %b
  %r = sext <8 x i1> %c to <8 x i16>
  ret <8 x i16> %r
}
