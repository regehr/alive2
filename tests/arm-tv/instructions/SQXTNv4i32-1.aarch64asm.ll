; sqxtn2 narrows each element, saturating it as a signed value, into the upper half of the
; destination
define <4 x i32> @f(<4 x i32> %d, <2 x i64> %a) {
  %dl = shufflevector <4 x i32> %d, <4 x i32> poison, <2 x i32> <i32 0, i32 1>
  %c1 = call <2 x i64> @llvm.smin.v2i64(<2 x i64> %a, <2 x i64> splat (i64 2147483647))
  %c2 = call <2 x i64> @llvm.smax.v2i64(<2 x i64> %c1, <2 x i64> splat (i64 -2147483648))
  %t = trunc <2 x i64> %c2 to <2 x i32>
  %r = shufflevector <2 x i32> %dl, <2 x i32> %t, <4 x i32> <i32 0, i32 1, i32 2, i32 3>
  ret <4 x i32> %r
}
