define <vscale x 8 x i16> @test(<vscale x 4 x i16> %a, <vscale x 4 x i16> %b) {
  %r = call <vscale x 8 x i16> @llvm.vector.interleave2.nxv8i16(<vscale x 4 x i16> %a, <vscale x 4 x i16> %b)
  ret <vscale x 8 x i16> %r
}
