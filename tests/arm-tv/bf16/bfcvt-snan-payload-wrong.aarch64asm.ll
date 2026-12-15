; CHECK: 1 incorrect transformations
; claims the default NaN (0x7fc0)
define i16 @f() "target-features"="+bf16" {
  ret i16 32704
}
