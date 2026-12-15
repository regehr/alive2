; CHECK: 1 incorrect transformations
; claims the addend (0x7e05) comes through
define i16 @f() "target-features"="+fullfp16" {
  ret i16 32261
}
