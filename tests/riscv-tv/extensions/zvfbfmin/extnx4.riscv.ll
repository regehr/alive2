define <vscale x 4 x float> @f(<vscale x 4 x bfloat> %x) "target-features"="+zvfbfmin" {
  %r = fpext <vscale x 4 x bfloat> %x to <vscale x 4 x float>
  ret <vscale x 4 x float> %r
}
