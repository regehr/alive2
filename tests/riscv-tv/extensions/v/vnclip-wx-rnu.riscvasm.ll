; vnclip.wx under round-to-nearest-up, with the shift amount in a register:
; only its low lg2(2 * SEW) = 4 bits are used
define <vscale x 8 x i8> @test(<vscale x 8 x i16> %x, i64 %s) {
  %s16 = trunc i64 %s to i16
  %d = and i16 %s16, 15
  %dz = icmp eq i16 %d, 0
  %dm = sub i16 %d, 1
  %dm1 = select i1 %dz, i16 0, i16 %dm
  %dh = insertelement <vscale x 8 x i16> poison, i16 %d, i64 0
  %dv = shufflevector <vscale x 8 x i16> %dh, <vscale x 8 x i16> poison, <vscale x 8 x i32> zeroinitializer
  %mh = insertelement <vscale x 8 x i16> poison, i16 %dm1, i64 0
  %mv = shufflevector <vscale x 8 x i16> %mh, <vscale x 8 x i16> poison, <vscale x 8 x i32> zeroinitializer
  %q = ashr <vscale x 8 x i16> %x, %dv
  %b = lshr <vscale x 8 x i16> %x, %mv
  %bit = trunc <vscale x 8 x i16> %b to <vscale x 8 x i1>
  %up = select i1 %dz, <vscale x 8 x i1> zeroinitializer, <vscale x 8 x i1> %bit
  %inc = zext <vscale x 8 x i1> %up to <vscale x 8 x i16>
  %r = add <vscale x 8 x i16> %q, %inc
  %lo = call <vscale x 8 x i16> @llvm.smax.nxv8i16(<vscale x 8 x i16> %r, <vscale x 8 x i16> splat (i16 -128))
  %c = call <vscale x 8 x i16> @llvm.smin.nxv8i16(<vscale x 8 x i16> %lo, <vscale x 8 x i16> splat (i16 127))
  %t = trunc <vscale x 8 x i16> %c to <vscale x 8 x i8>
  ret <vscale x 8 x i8> %t
}
