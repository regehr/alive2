; TEST-ARGS: --single-vscale=2
; a masked operation on a fractional group, whose result is widened to a
; whole register
define <vscale x 4 x i8> @test(<vscale x 4 x i1> %m, <vscale x 4 x i8> %a, <vscale x 4 x i8> %b) {
  %s = add <vscale x 4 x i8> %a, %b
  %r = select <vscale x 4 x i1> %m, <vscale x 4 x i8> %s, <vscale x 4 x i8> %a
  ret <vscale x 4 x i8> %r
}
