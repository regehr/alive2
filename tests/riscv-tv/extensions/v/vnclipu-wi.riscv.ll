; an unsigned saturating truncation is vnclipu.wi with a shift of 0, which does not depend on vxrm
define <vscale x 8 x i8> @test(<vscale x 8 x i16> %x) {
  %m = call <vscale x 8 x i16> @llvm.umin.nxv8i16(<vscale x 8 x i16> %x, <vscale x 8 x i16> splat (i16 255))
  %r = trunc <vscale x 8 x i16> %m to <vscale x 8 x i8>
  ret <vscale x 8 x i8> %r
}
