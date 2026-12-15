; among qNaNs the addend (0x7e05) comes first, before op1 (0x7e03)
define i16 @f() "target-features"="+fullfp16" {
  ret i16 32261
}
