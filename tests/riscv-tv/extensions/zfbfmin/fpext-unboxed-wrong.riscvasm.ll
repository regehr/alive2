; CHECK: 1 incorrect transformations

; fmv.w.x boxes the bits only to single precision, so fcvt.s.bf16 sees a
; canonical NaN rather than the bfloat in the low 16 bits
define float @f(i16 zeroext %bits) "target-features"="+zfbfmin" {
  %x = bitcast i16 %bits to bfloat
  %r = fpext bfloat %x to float
  ret float %r
}
