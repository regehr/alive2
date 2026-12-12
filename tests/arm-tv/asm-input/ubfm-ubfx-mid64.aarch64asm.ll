; CHECK: 1 correct
; UBFX fall-through in lift_ubfm (UBFMXri immr=8, imms=23)

define i64 @f(i64 %unused, i64 %a) {
  %s = lshr i64 %a, 8
  %r = and i64 %s, 65535
  ret i64 %r
}
