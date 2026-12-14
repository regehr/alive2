; the difference is computed without overflow and then halved, rounding down
define <4 x i32> @f(<4 x i32> %a, <4 x i32> %b) {
  %x = sext <4 x i32> %a to <4 x i64>
  %y = sext <4 x i32> %b to <4 x i64>
  %d = sub <4 x i64> %x, %y
  %h = ashr <4 x i64> %d, splat (i64 1)
  %r = trunc <4 x i64> %h to <4 x i32>
  ret <4 x i32> %r
}
