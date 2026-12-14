define <vscale x 4 x bfloat> @f(<vscale x 4 x bfloat> %a, <vscale x 4 x bfloat> %b) "target-features"="+zvfbfmin" {
  ret <vscale x 4 x bfloat> %b
}
