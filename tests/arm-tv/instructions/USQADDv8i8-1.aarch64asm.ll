define <8 x i8> @f(<8 x i8> %d, <8 x i8> %n) {
  %x = zext <8 x i8> %d to <8 x i10>
  %y = sext <8 x i8> %n to <8 x i10>
  %s = add <8 x i10> %x, %y
  %c = call <8 x i10> @llvm.smax.v8i10(<8 x i10> %s, <8 x i10> zeroinitializer)
  %e = call <8 x i10> @llvm.smin.v8i10(<8 x i10> %c, <8 x i10> splat (i10 255))
  %r = trunc <8 x i10> %e to <8 x i8>
  ret <8 x i8> %r
}
