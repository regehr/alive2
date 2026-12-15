; FPMulAdd in every lane of FMLA: a qNaN addend (0x7e05) with inf * 0 gives
; the default NaN (0x7e00)
define i64 @f() "target-features"="+fullfp16" {
  ret i64 9079395389357981184
}
