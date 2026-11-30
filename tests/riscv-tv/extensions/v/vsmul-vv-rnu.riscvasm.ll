; vsmul.vv on Q15 values under round-to-nearest-up: (a * b + 2^14) >> 15,
; saturated to the i16 range
define <vscale x 4 x i16> @test(<vscale x 4 x i16> %a, <vscale x 4 x i16> %b) {
  %ea = sext <vscale x 4 x i16> %a to <vscale x 4 x i32>
  %eb = sext <vscale x 4 x i16> %b to <vscale x 4 x i32>
  %p = mul <vscale x 4 x i32> %ea, %eb
  %pr = add <vscale x 4 x i32> %p, splat (i32 16384)
  %q = ashr <vscale x 4 x i32> %pr, splat (i32 15)
  %c = call <vscale x 4 x i32> @llvm.smin.nxv4i32(<vscale x 4 x i32> %q, <vscale x 4 x i32> splat (i32 32767))
  %t = trunc <vscale x 4 x i32> %c to <vscale x 4 x i16>
  ret <vscale x 4 x i16> %t
}
