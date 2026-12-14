; rsubhn2 computes the high half of the rounded difference, and writes it to the
; upper half of the destination, keeping the lower half
define <16 x i8> @f(<16 x i8> %d0, <8 x i16> %a, <8 x i16> %b) {
  %dl = shufflevector <16 x i8> %d0, <16 x i8> poison, <8 x i32> <i32 0, i32 1, i32 2, i32 3, i32 4, i32 5, i32 6, i32 7>
  %s = sub <8 x i16> %a, %b
  %t = add <8 x i16> %s, splat (i16 128)
  %h = lshr <8 x i16> %t, splat (i16 8)
  %n = trunc <8 x i16> %h to <8 x i8>
  %r = shufflevector <8 x i8> %dl, <8 x i8> %n, <16 x i32> <i32 0, i32 1, i32 2, i32 3, i32 4, i32 5, i32 6, i32 7, i32 8, i32 9, i32 10, i32 11, i32 12, i32 13, i32 14, i32 15>
  ret <16 x i8> %r
}
