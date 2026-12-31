; TEST-ARGS: --single-vscale=2
; a masked compare, with mask agnostic inactive elements
define <vscale x 8 x i1> @test(<vscale x 8 x i1> %m, <vscale x 8 x i8> %a, <vscale x 8 x i8> %b) {
  %c = icmp eq <vscale x 8 x i8> %a, %b
  %r = and <vscale x 8 x i1> %c, %m
  ret <vscale x 8 x i1> %r
}
