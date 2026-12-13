define <2 x i32> @f(<2 x i64> %a, <2 x i64> %b) {
  %s = add <2 x i64> %a, %b
  %r = add <2 x i64> %s, splat (i64 2147483648)
  %h = lshr <2 x i64> %r, splat (i64 32)
  %t = trunc <2 x i64> %h to <2 x i32>
  ret <2 x i32> %t
}
