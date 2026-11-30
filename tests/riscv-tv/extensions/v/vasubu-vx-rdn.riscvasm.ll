; vasubu.vx under round-down; a difference that goes negative wraps
define <vscale x 8 x i8> @test(<vscale x 8 x i8> %a, i8 %b) {
  %ea = zext <vscale x 8 x i8> %a to <vscale x 8 x i16>
  %b16 = zext i8 %b to i16
  %bh = insertelement <vscale x 8 x i16> poison, i16 %b16, i64 0
  %eb = shufflevector <vscale x 8 x i16> %bh, <vscale x 8 x i16> poison, <vscale x 8 x i32> zeroinitializer
  %v = sub <vscale x 8 x i16> %ea, %eb
  %q = ashr <vscale x 8 x i16> %v, splat (i16 1)
  %t = trunc <vscale x 8 x i16> %q to <vscale x 8 x i8>
  ret <vscale x 8 x i8> %t
}
