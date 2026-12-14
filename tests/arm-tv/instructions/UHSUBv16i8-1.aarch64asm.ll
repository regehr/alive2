; the difference is computed without overflow and then halved, rounding down
define <16 x i8> @f(<16 x i8> %a, <16 x i8> %b) {
  %x = zext <16 x i8> %a to <16 x i16>
  %y = zext <16 x i8> %b to <16 x i16>
  %d = sub <16 x i16> %x, %y
  %h = ashr <16 x i16> %d, splat (i16 1)
  %r = trunc <16 x i16> %h to <16 x i8>
  ret <16 x i8> %r
}
