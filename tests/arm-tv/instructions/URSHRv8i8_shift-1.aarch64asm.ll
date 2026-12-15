define <8 x i8> @f(<8 x i8> %a) {
  %e = zext <8 x i8> %a to <8 x i16>
  %s = add <8 x i16> %e, splat (i16 4)
  %t = lshr <8 x i16> %s, splat (i16 3)
  %r = trunc <8 x i16> %t to <8 x i8>
  ret <8 x i8> %r
}
