; CHECK: 1 correct
; largest imms reaching the SBFX fall-through (SBFMXri immr=1, imms=62)

define i64 @f(i64 %unused, i64 %a) {
  %t = shl i64 %a, 1
  %r = ashr i64 %t, 2
  ret i64 %r
}
