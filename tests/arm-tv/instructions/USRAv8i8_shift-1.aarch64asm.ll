define <8 x i8> @f(<8 x i8> %acc, <8 x i8> %a) {
  %s = lshr <8 x i8> %a, splat (i8 3)
  %r = add <8 x i8> %acc, %s
  ret <8 x i8> %r
}
