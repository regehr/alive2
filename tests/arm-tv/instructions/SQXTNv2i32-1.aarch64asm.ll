; sqxtn narrows each element, saturating it as a signed value
define <2 x i32> @f(<2 x i64> %a) {
  %c1 = call <2 x i64> @llvm.smin.v2i64(<2 x i64> %a, <2 x i64> splat (i64 2147483647))
  %c2 = call <2 x i64> @llvm.smax.v2i64(<2 x i64> %c1, <2 x i64> splat (i64 -2147483648))
  %t = trunc <2 x i64> %c2 to <2 x i32>
  ret <2 x i32> %t
}
