; sqxtn2 narrows each element, saturating it as a signed value, into the upper half of the
; destination
define <16 x i8> @f(<16 x i8> %d, <8 x i16> %a) {
  %dl = shufflevector <16 x i8> %d, <16 x i8> poison, <8 x i32> <i32 0, i32 1, i32 2, i32 3, i32 4, i32 5, i32 6, i32 7>
  %c1 = call <8 x i16> @llvm.smin.v8i16(<8 x i16> %a, <8 x i16> splat (i16 127))
  %c2 = call <8 x i16> @llvm.smax.v8i16(<8 x i16> %c1, <8 x i16> splat (i16 -128))
  %t = trunc <8 x i16> %c2 to <8 x i8>
  %r = shufflevector <8 x i8> %dl, <8 x i8> %t, <16 x i32> <i32 0, i32 1, i32 2, i32 3, i32 4, i32 5, i32 6, i32 7, i32 8, i32 9, i32 10, i32 11, i32 12, i32 13, i32 14, i32 15>
  ret <16 x i8> %r
}
