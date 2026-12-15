; FPMulAdd: a qNaN addend with inf * 0 gives the default NaN (0x7e00), not
; the addend
define i16 @f() "target-features"="+fullfp16" {
  ret i16 32256
}
