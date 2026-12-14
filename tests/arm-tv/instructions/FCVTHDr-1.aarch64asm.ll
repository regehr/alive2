; FCVT's NaN result is FPConvertNaN's: the sign is kept, the result is quiet,
; and the payload is truncated or zero-extended, which fptrunc allows

define half @f(double %a) {
  %r = fptrunc double %a to half
  ret half %r
}
