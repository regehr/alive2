; the shift is the signed low byte of x1: here -2, a rounding right shift
; by 2

define i64 @f(i64 %a) {
  %w = zext i64 %a to i65
  %s = add i65 %w, 2
  %t = lshr i65 %s, 2
  %r = trunc i65 %t to i64
  ret i64 %r
}
