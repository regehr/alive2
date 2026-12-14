; llc widens bfloat with integer ops: fmv.x.w, slli 16, fmv.w.x

define float @f(bfloat %x) {
  %r = fpext bfloat %x to float
  ret float %r
}
