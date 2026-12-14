; elementwise smax
define <8 x i8> @f(<8 x i8> %a, <8 x i8> %b) {
  %r = call <8 x i8> @llvm.smax.v8i8(<8 x i8> %a, <8 x i8> %b)
  ret <8 x i8> %r
}
