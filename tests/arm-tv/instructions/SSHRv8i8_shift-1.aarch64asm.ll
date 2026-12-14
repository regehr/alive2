; sshr is an arithmetic shift right by an immediate
define <8 x i8> @f(<8 x i8> %a) {
  %r = ashr <8 x i8> %a, splat (i8 3)
  ret <8 x i8> %r
}
