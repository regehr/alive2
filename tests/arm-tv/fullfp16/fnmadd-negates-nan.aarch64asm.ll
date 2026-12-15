; FNMADD applies FPNeg to the addend before FPMulAdd, so a NaN addend
; (0x7e05) comes out with its sign flipped (0xfe05)
define i16 @f() "target-features"="+fullfp16" {
  ret i16 -507
}
