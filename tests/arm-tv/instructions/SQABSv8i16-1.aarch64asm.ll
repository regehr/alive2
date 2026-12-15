define <8 x i16> @f(<8 x i16> %a) {
  %abs = call <8 x i16> @llvm.abs.v8i16(<8 x i16> %a, i1 false)
  %min = icmp eq <8 x i16> %a, splat (i16 -32768)
  %r = select <8 x i1> %min, <8 x i16> splat (i16 32767), <8 x i16> %abs
  ret <8 x i16> %r
}
