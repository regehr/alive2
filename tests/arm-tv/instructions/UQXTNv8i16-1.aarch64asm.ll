; uqxtn2 narrows each element, saturating it as an unsigned value, into the upper half of the
; destination
define <8 x i16> @f(<8 x i16> %d, <4 x i32> %a) {
  %dl = shufflevector <8 x i16> %d, <8 x i16> poison, <4 x i32> <i32 0, i32 1, i32 2, i32 3>
  %c2 = call <4 x i32> @llvm.umin.v4i32(<4 x i32> %a, <4 x i32> splat (i32 65535))
  %t = trunc <4 x i32> %c2 to <4 x i16>
  %r = shufflevector <4 x i16> %dl, <4 x i16> %t, <8 x i32> <i32 0, i32 1, i32 2, i32 3, i32 4, i32 5, i32 6, i32 7>
  ret <8 x i16> %r
}
