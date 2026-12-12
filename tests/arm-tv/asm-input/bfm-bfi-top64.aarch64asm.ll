; CHECK: 1 correct
; BFI of one bit into bit 63 (BFMXri immr=1, imms=0)

define i64 @f(i64 %a, i64 %b) {
  %lo = and i64 %a, 9223372036854775807 ; 0x7fffffffffffffff
  %hi = shl i64 %b, 63
  %r = or i64 %hi, %lo
  ret i64 %r
}
