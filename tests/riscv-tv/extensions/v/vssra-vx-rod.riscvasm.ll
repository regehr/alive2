; vssra.vx under round-to-odd, with the amount in a register: only its
; low lg2(SEW) = 3 bits are used
define <vscale x 8 x i8> @test(<vscale x 8 x i8> %x, i64 %s) {
  %s8 = trunc i64 %s to i8
  %d = and i8 %s8, 7
  %dh = insertelement <vscale x 8 x i8> poison, i8 %d, i64 0
  %dv = shufflevector <vscale x 8 x i8> %dh, <vscale x 8 x i8> poison, <vscale x 8 x i32> zeroinitializer
  %q = ashr <vscale x 8 x i8> %x, %dv
  %bit = shl <vscale x 8 x i8> splat (i8 1), %dv
  %lowmask = sub <vscale x 8 x i8> %bit, splat (i8 1)
  %low = and <vscale x 8 x i8> %x, %lowmask
  %lownz = icmp ne <vscale x 8 x i8> %low, zeroinitializer
  %qodd = trunc <vscale x 8 x i8> %q to <vscale x 8 x i1>
  %qeven = xor <vscale x 8 x i1> %qodd, splat (i1 true)
  %up = and <vscale x 8 x i1> %qeven, %lownz
  %inc = zext <vscale x 8 x i1> %up to <vscale x 8 x i8>
  %r = add <vscale x 8 x i8> %q, %inc
  ret <vscale x 8 x i8> %r
}
