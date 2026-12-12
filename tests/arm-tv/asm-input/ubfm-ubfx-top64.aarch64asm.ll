; CHECK: 1 correct
; largest imms reaching the UBFX fall-through (UBFMXri immr=62, imms=62)

define i64 @f(i64 %unused, i64 %a) {
  %s = lshr i64 %a, 62
  %r = and i64 %s, 1
  ret i64 %r
}
