; CHECK: 1 correct
; BFI of a 31-bit field at bit 1 (BFMWri immr=31, imms=30)

define i32 @f(i32 %a, i32 %b) {
  %lo = and i32 %a, 1
  %hi = shl i32 %b, 1
  %r = or i32 %hi, %lo
  ret i32 %r
}
