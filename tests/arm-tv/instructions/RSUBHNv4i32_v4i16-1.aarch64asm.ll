; rsubhn computes the high half of the rounded difference
define <4 x i16> @f(<4 x i32> %a, <4 x i32> %b) {
  %s = sub <4 x i32> %a, %b
  %t = add <4 x i32> %s, splat (i32 32768)
  %h = lshr <4 x i32> %t, splat (i32 16)
  %n = trunc <4 x i32> %h to <4 x i16>
  %r = add <4 x i16> %n, zeroinitializer
  ret <4 x i16> %r
}
