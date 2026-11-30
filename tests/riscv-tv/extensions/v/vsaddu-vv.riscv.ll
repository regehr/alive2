define <vscale x 8 x i16> @test(<vscale x 8 x i16> %a, <vscale x 8 x i16> %b) {
  %r = call <vscale x 8 x i16> @llvm.uadd.sat.nxv8i16(<vscale x 8 x i16> %a, <vscale x 8 x i16> %b)
  ret <vscale x 8 x i16> %r
}
