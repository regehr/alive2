; CHECK: 1 correct
; UBFX with immr=0 that is not UXTB/UXTH (UBFMWri immr=0, imms=4)

define i32 @f(i32 %unused, i32 %a) {
  %r = and i32 %a, 31
  ret i32 %r
}
