; rsubhn computes the high half of the rounded difference
define <2 x i32> @f(<2 x i64> %a, <2 x i64> %b) {
  %s = sub <2 x i64> %a, %b
  %t = add <2 x i64> %s, splat (i64 2147483648)
  %h = lshr <2 x i64> %t, splat (i64 32)
  %n = trunc <2 x i64> %h to <2 x i32>
  %r = add <2 x i32> %n, zeroinitializer
  ret <2 x i32> %r
}
