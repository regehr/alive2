; vssra.vv under round-to-nearest-up, with a different amount in each lane
; (the low 4 bits of vs1); an amount of zero leaves the lane alone
define <vscale x 4 x i16> @test(<vscale x 4 x i16> %x, <vscale x 4 x i16> %s) {
  %d = and <vscale x 4 x i16> %s, splat (i16 15)
  %dz = icmp eq <vscale x 4 x i16> %d, zeroinitializer
  %dm = sub <vscale x 4 x i16> %d, splat (i16 1)
  %dm1 = select <vscale x 4 x i1> %dz, <vscale x 4 x i16> zeroinitializer, <vscale x 4 x i16> %dm
  %q = ashr <vscale x 4 x i16> %x, %d
  %b = lshr <vscale x 4 x i16> %x, %dm1
  %bit = trunc <vscale x 4 x i16> %b to <vscale x 4 x i1>
  %up = select <vscale x 4 x i1> %dz, <vscale x 4 x i1> zeroinitializer, <vscale x 4 x i1> %bit
  %inc = zext <vscale x 4 x i1> %up to <vscale x 4 x i16>
  %r = add <vscale x 4 x i16> %q, %inc
  ret <vscale x 4 x i16> %r
}
