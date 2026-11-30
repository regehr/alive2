; vsmul.vx at SEW = 64 under round-down: the 128-bit product shifted
; right by 63, saturated to the i64 range
define <vscale x 1 x i64> @test(<vscale x 1 x i64> %a, i64 %b) {
  %ea = sext <vscale x 1 x i64> %a to <vscale x 1 x i128>
  %b128 = sext i64 %b to i128
  %bh = insertelement <vscale x 1 x i128> poison, i128 %b128, i64 0
  %eb = shufflevector <vscale x 1 x i128> %bh, <vscale x 1 x i128> poison, <vscale x 1 x i32> zeroinitializer
  %p = mul <vscale x 1 x i128> %ea, %eb
  %q = ashr <vscale x 1 x i128> %p, splat (i128 63)
  %c = call <vscale x 1 x i128> @llvm.smin.nxv1i128(<vscale x 1 x i128> %q, <vscale x 1 x i128> splat (i128 9223372036854775807))
  %t = trunc <vscale x 1 x i128> %c to <vscale x 1 x i64>
  ret <vscale x 1 x i64> %t
}
