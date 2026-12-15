; FPRoundInt in every lane: an sNaN (0x7c01) is quieted (0x7e01)
define i64 @f() "target-features"="+fullfp16" {
  ret i64 9079676868629724673
}
