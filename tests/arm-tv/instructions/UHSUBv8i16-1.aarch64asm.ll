; the difference is computed without overflow and then halved, rounding down
define <8 x i16> @f(<8 x i16> %a, <8 x i16> %b) {
  %x = zext <8 x i16> %a to <8 x i32>
  %y = zext <8 x i16> %b to <8 x i32>
  %d = sub <8 x i32> %x, %y
  %h = ashr <8 x i32> %d, splat (i32 1)
  %r = trunc <8 x i32> %h to <8 x i16>
  ret <8 x i16> %r
}
