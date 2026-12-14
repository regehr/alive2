; FCVT's NaN result is FPConvertNaN's: the sign is kept, the result is quiet,
; and the payload is truncated or zero-extended, which fptrunc allows

define half @f(float %a) {
  %r = fptrunc float %a to half
  ret half %r
}
