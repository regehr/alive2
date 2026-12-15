define <vscale x 4 x half> @f(<vscale x 4 x half> %a, <vscale x 4 x half> %b) "target-features"="+zvfh" {
  %r = fadd <vscale x 4 x half> %a, %b
  ret <vscale x 4 x half> %r
}
