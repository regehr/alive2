; fmv.h.x boxes the bits properly
define float @f(i16 zeroext %bits) "target-features"="+zfbfmin" {
  %x = bitcast i16 %bits to bfloat
  %r = fpext bfloat %x to float
  ret float %r
}
