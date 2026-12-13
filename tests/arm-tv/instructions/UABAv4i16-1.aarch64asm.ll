define <4 x i16> @f(<4 x i16> %acc, <4 x i16> %a, <4 x i16> %b) {
  %mx = call <4 x i16> @llvm.umax.v4i16(<4 x i16> %a, <4 x i16> %b)
  %mn = call <4 x i16> @llvm.umin.v4i16(<4 x i16> %a, <4 x i16> %b)
  %d = sub <4 x i16> %mx, %mn
  %r = add <4 x i16> %acc, %d
  ret <4 x i16> %r
}
