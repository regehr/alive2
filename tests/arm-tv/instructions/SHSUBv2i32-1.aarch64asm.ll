; the difference is computed without overflow and then halved, rounding down
define <2 x i32> @f(<2 x i32> %a, <2 x i32> %b) {
  %x = sext <2 x i32> %a to <2 x i64>
  %y = sext <2 x i32> %b to <2 x i64>
  %d = sub <2 x i64> %x, %y
  %h = ashr <2 x i64> %d, splat (i64 1)
  %r = trunc <2 x i64> %h to <2 x i32>
  ret <2 x i32> %r
}
