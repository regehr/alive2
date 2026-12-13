define <4 x i32> @f(<4 x i32> %d, <2 x i64> %a, <2 x i64> %b) {
  %s = add <2 x i64> %a, %b
  %r = add <2 x i64> %s, splat (i64 2147483648)
  %h = lshr <2 x i64> %r, splat (i64 32)
  %t = trunc <2 x i64> %h to <2 x i32>
  %w = shufflevector <2 x i32> %t, <2 x i32> poison, <4 x i32> <i32 0, i32 1, i32 poison, i32 poison>
  %o = shufflevector <4 x i32> %d, <4 x i32> %w, <4 x i32> <i32 0, i32 1, i32 4, i32 5>
  ret <4 x i32> %o
}
