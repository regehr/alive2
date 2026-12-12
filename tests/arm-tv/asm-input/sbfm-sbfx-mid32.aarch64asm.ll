; CHECK: 1 correct
; SBFX fall-through in lift_sbfm (SBFMWri immr=3, imms=7)

define i32 @f(i32 %unused, i32 %a) {
  %t = shl i32 %a, 24
  %r = ashr i32 %t, 27
  ret i32 %r
}
