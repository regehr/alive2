; the difference is computed without overflow and then halved, rounding down
define <4 x i16> @f(<4 x i16> %a, <4 x i16> %b) {
  %x = sext <4 x i16> %a to <4 x i32>
  %y = sext <4 x i16> %b to <4 x i32>
  %d = sub <4 x i32> %x, %y
  %h = ashr <4 x i32> %d, splat (i32 1)
  %r = trunc <4 x i32> %h to <4 x i16>
  ret <4 x i16> %r
}
