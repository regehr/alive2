; FCVT's NaN result is FPConvertNaN's: the sign is kept, the result is quiet,
; and the payload is truncated or zero-extended, which fpext allows

define double @f(half %a) {
  %r = fpext half %a to double
  ret double %r
}
