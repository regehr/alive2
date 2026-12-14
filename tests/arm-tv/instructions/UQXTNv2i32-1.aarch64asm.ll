; uqxtn narrows each element, saturating it as an unsigned value
define <2 x i32> @f(<2 x i64> %a) {
  %c2 = call <2 x i64> @llvm.umin.v2i64(<2 x i64> %a, <2 x i64> splat (i64 4294967295))
  %t = trunc <2 x i64> %c2 to <2 x i32>
  ret <2 x i32> %t
}
