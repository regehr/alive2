define <16 x i8> @f(<16 x i8> %acc, <16 x i8> %a, <16 x i8> %b) {
  %mx = call <16 x i8> @llvm.umax.v16i8(<16 x i8> %a, <16 x i8> %b)
  %mn = call <16 x i8> @llvm.umin.v16i8(<16 x i8> %a, <16 x i8> %b)
  %d = sub <16 x i8> %mx, %mn
  %r = add <16 x i8> %acc, %d
  ret <16 x i8> %r
}
