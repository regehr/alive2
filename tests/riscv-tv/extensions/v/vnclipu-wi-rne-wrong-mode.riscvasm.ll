; CHECK: 1 incorrect transformations
; the source rounds to nearest even, but the code sets vxrm to rnu
define <vscale x 8 x i8> @test(<vscale x 8 x i16> %x) {
  %q = lshr <vscale x 8 x i16> %x, splat (i16 4)
  %rem = and <vscale x 8 x i16> %x, splat (i16 15)
  %gt = icmp ugt <vscale x 8 x i16> %rem, splat (i16 8)
  %eq = icmp eq <vscale x 8 x i16> %rem, splat (i16 8)
  %odd = trunc <vscale x 8 x i16> %q to <vscale x 8 x i1>
  %tie = and <vscale x 8 x i1> %eq, %odd
  %up = or <vscale x 8 x i1> %gt, %tie
  %inc = zext <vscale x 8 x i1> %up to <vscale x 8 x i16>
  %r = add <vscale x 8 x i16> %q, %inc
  %c = call <vscale x 8 x i16> @llvm.umin.nxv8i16(<vscale x 8 x i16> %r, <vscale x 8 x i16> splat (i16 255))
  %t = trunc <vscale x 8 x i16> %c to <vscale x 8 x i8>
  ret <vscale x 8 x i8> %t
}
