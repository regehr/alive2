; vasub.vv under round-to-odd: the low bit of the difference is jammed
; into the result's low bit
define <vscale x 8 x i8> @test(<vscale x 8 x i8> %a, <vscale x 8 x i8> %b) {
  %ea = sext <vscale x 8 x i8> %a to <vscale x 8 x i16>
  %eb = sext <vscale x 8 x i8> %b to <vscale x 8 x i16>
  %v = sub <vscale x 8 x i16> %ea, %eb
  %q = ashr <vscale x 8 x i16> %v, splat (i16 1)
  %qodd = trunc <vscale x 8 x i16> %q to <vscale x 8 x i1>
  %vodd = trunc <vscale x 8 x i16> %v to <vscale x 8 x i1>
  %qeven = xor <vscale x 8 x i1> %qodd, splat (i1 true)
  %up = and <vscale x 8 x i1> %qeven, %vodd
  %inc = zext <vscale x 8 x i1> %up to <vscale x 8 x i16>
  %r = add <vscale x 8 x i16> %q, %inc
  %t = trunc <vscale x 8 x i16> %r to <vscale x 8 x i8>
  ret <vscale x 8 x i8> %t
}
