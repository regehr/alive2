define <8 x i8> @f(<8 x i16> %a) {
  %s = lshr <8 x i16> %a, splat (i16 3)
  %d = call <8 x i16> @llvm.umin.v8i16(<8 x i16> %s, <8 x i16> splat (i16 255))
  %r = trunc <8 x i16> %d to <8 x i8>
  ret <8 x i8> %r
}
