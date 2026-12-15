define <vscale x 4 x float> @f(<vscale x 4 x half> %a) "target-features"="+zvfh" {
  %r = fpext <vscale x 4 x half> %a to <vscale x 4 x float>
  ret <vscale x 4 x float> %r
}
