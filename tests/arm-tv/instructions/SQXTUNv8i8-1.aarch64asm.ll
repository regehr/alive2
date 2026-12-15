define <8 x i8> @f(<8 x i16> %a) {
  %c = call <8 x i16> @llvm.smax.v8i16(<8 x i16> %a, <8 x i16> zeroinitializer)
  %d = call <8 x i16> @llvm.smin.v8i16(<8 x i16> %c, <8 x i16> splat (i16 255))
  %r = trunc <8 x i16> %d to <8 x i8>
  ret <8 x i8> %r
}
