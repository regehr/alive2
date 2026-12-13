define <8 x i8> @f(<8 x i8> %acc, <8 x i8> %a, <8 x i8> %b) {
  %mx = call <8 x i8> @llvm.umax.v8i8(<8 x i8> %a, <8 x i8> %b)
  %mn = call <8 x i8> @llvm.umin.v8i8(<8 x i8> %a, <8 x i8> %b)
  %d = sub <8 x i8> %mx, %mn
  %r = add <8 x i8> %acc, %d
  ret <8 x i8> %r
}
