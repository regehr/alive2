; FPRoundInt: a NaN goes through FPProcessNaN, so an sNaN (0x7c01) is
; quieted (0x7e01), payload kept
define i16 @f() "target-features"="+fullfp16" {
  ret i16 32257
}
