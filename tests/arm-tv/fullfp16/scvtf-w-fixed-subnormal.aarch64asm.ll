; scvtf h0, w0, #30 on 4129: 4129 * 2^-30 is 64.52 units of 2^-24, the
; smallest half subnormal, and FixedToFP rounds it once, to 65 units
; (0x0041). rounding 4129 to half first (4128) and then scaling would land
; exactly halfway and give 64 units
define i16 @f() "target-features"="+fullfp16" {
  ret i16 65
}
