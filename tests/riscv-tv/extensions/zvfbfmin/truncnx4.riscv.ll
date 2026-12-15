define <vscale x 4 x bfloat> @f(<vscale x 4 x float> %x) "target-features"="+zvfbfmin" {
  %r = fptrunc <vscale x 4 x float> %x to <vscale x 4 x bfloat>
  ret <vscale x 4 x bfloat> %r
}
