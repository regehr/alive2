define <vscale x 2 x i64> @test(<vscale x 2 x i64> %a, <vscale x 2 x i64> %b) {
  %r = call <vscale x 2 x i64> @llvm.ssub.sat.nxv2i64(<vscale x 2 x i64> %a, <vscale x 2 x i64> %b)
  ret <vscale x 2 x i64> %r
}
