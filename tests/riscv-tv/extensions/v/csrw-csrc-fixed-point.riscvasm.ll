; csrw (csrrw) and csrc (csrrc) on the fixed-point CSRs: vxrm keeps the low
; two bits of what is written, and csrc clears the bits of vxsat that are set
; in rs1
define i64 @test(i64 %a, i64 %c) {
  %rm = and i64 %a, 3
  %rm2 = shl i64 %rm, 1
  %c1 = and i64 %c, 1
  %sat = xor i64 %c1, 1
  %r = or i64 %rm2, %sat
  ret i64 %r
}
