; ERROR: the BF16 conversions are reserved unless SEW = 16
define <4 x float> @f(<4 x bfloat> %x) "target-features"="+zvfbfmin" {
  %r = fpext <4 x bfloat> %x to <4 x float>
  ret <4 x float> %r
}
