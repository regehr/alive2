; CHECK: 1 correct
; BFXIL extracting a field that reaches bit 63 (BFMXri immr=8, imms=63)

define i64 @f(i64 %a, i64 %b) {
  %hi = and i64 %a, -72057594037927936 ; 0xff00000000000000
  %lo = lshr i64 %b, 8
  %r = or i64 %hi, %lo
  ret i64 %r
}
