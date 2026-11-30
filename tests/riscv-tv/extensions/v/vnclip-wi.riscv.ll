; a signed saturating truncation is vnclip.wi with a shift of 0, which does not depend on vxrm
define <vscale x 8 x i8> @test(<vscale x 8 x i16> %x) {
  %a = call <vscale x 8 x i16> @llvm.smin.nxv8i16(<vscale x 8 x i16> %x, <vscale x 8 x i16> splat (i16 127))
  %b = call <vscale x 8 x i16> @llvm.smax.nxv8i16(<vscale x 8 x i16> %a, <vscale x 8 x i16> splat (i16 -128))
  %r = trunc <vscale x 8 x i16> %b to <vscale x 8 x i8>
  ret <vscale x 8 x i8> %r
}
