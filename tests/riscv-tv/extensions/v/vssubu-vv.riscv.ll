define <vscale x 16 x i8> @test(<vscale x 16 x i8> %a, <vscale x 16 x i8> %b) {
  %r = call <vscale x 16 x i8> @llvm.usub.sat.nxv16i8(<vscale x 16 x i8> %a, <vscale x 16 x i8> %b)
  ret <vscale x 16 x i8> %r
}
