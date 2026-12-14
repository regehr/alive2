; rsubhn2 computes the high half of the rounded difference, and writes it to the
; upper half of the destination, keeping the lower half
define <8 x i16> @f(<8 x i16> %d0, <4 x i32> %a, <4 x i32> %b) {
  %dl = shufflevector <8 x i16> %d0, <8 x i16> poison, <4 x i32> <i32 0, i32 1, i32 2, i32 3>
  %s = sub <4 x i32> %a, %b
  %t = add <4 x i32> %s, splat (i32 32768)
  %h = lshr <4 x i32> %t, splat (i32 16)
  %n = trunc <4 x i32> %h to <4 x i16>
  %r = shufflevector <4 x i16> %dl, <4 x i16> %n, <8 x i32> <i32 0, i32 1, i32 2, i32 3, i32 4, i32 5, i32 6, i32 7>
  ret <8 x i16> %r
}
