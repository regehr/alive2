; llc's fcvtxn plus integer rounding is right for everything but NaNs (see
; fptrunc-double-nan-payload.aarch64.ll)

define bfloat @f(double %a) {
  %r = fptrunc nnan double %a to bfloat
  ret bfloat %r
}
