define <8 x i8> @f(<8 x i8> %a) {
  %r = call <8 x i8> @llvm.abs.v8i8(<8 x i8> %a, i1 false)
  ret <8 x i8> %r
}
