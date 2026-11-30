; ceil((a + b) / 2) on signed bytes is vaadd with vxrm = rnu
define <vscale x 8 x i8> @test(<vscale x 8 x i8> %a, <vscale x 8 x i8> %b) {
  %ea = sext <vscale x 8 x i8> %a to <vscale x 8 x i16>
  %eb = sext <vscale x 8 x i8> %b to <vscale x 8 x i16>
  %s = add <vscale x 8 x i16> %ea, %eb
  %s1 = add <vscale x 8 x i16> %s, splat (i16 1)
  %h = ashr <vscale x 8 x i16> %s1, splat (i16 1)
  %r = trunc <vscale x 8 x i16> %h to <vscale x 8 x i8>
  ret <vscale x 8 x i8> %r
}
