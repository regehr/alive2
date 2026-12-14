; the difference is computed without overflow and then halved, rounding down
define <8 x i8> @f(<8 x i8> %a, <8 x i8> %b) {
  %x = sext <8 x i8> %a to <8 x i16>
  %y = sext <8 x i8> %b to <8 x i16>
  %d = sub <8 x i16> %x, %y
  %h = ashr <8 x i16> %d, splat (i16 1)
  %r = trunc <8 x i16> %h to <8 x i8>
  ret <8 x i8> %r
}
