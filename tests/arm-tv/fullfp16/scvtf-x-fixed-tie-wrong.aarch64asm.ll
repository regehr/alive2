; CHECK: 1 incorrect transformations
; claims the double-rounded result, 4096.0, for scvtf-x-fixed-one-rounding
define i16 @f() "target-features"="+fullfp16" {
  ret i16 27648
}
