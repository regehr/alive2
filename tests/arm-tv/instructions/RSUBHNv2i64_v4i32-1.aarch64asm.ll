; rsubhn2 computes the high half of the rounded difference, and writes it to the
; upper half of the destination, keeping the lower half
define <4 x i32> @f(<4 x i32> %d0, <2 x i64> %a, <2 x i64> %b) {
  %dl = shufflevector <4 x i32> %d0, <4 x i32> poison, <2 x i32> <i32 0, i32 1>
  %s = sub <2 x i64> %a, %b
  %t = add <2 x i64> %s, splat (i64 2147483648)
  %h = lshr <2 x i64> %t, splat (i64 32)
  %n = trunc <2 x i64> %h to <2 x i32>
  %r = shufflevector <2 x i32> %dl, <2 x i32> %n, <4 x i32> <i32 0, i32 1, i32 2, i32 3>
  ret <4 x i32> %r
}
