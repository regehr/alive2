; scvtf h0, x0, #50 on 0x4008000000000001 = 2^62 + 2^51 + 1: the exact
; value 4098 + 2^-50 is just above halfway between 4096 and 4100, so
; FixedToFP's single rounding gives 4100.0 (0x6c01). converting to double
; first would lose the 1 and tie to even, 4096.0
define i16 @f() "target-features"="+fullfp16" {
  ret i16 27649
}
